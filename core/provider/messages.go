package provider

import (
	"bufio"
	"bytes"
	"context"
	"encoding/base64"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"net/http"
	"regexp"
	"strconv"
	"strings"
	"sync"

	"kon.kitsu.red/core/provider/wire"
	"kon.kitsu.red/core/session"
	"kon.kitsu.red/core/tokens"
	"kon.kitsu.red/core/typedid"
)

// messagesModel implements backend for Anthropic's Messages API. Like the chat
// backend it owns every byte on the wire; there is no SDK in between.
type messagesModel struct {
	client *http.Client
	// retry is how transient failures are retried; see retryPolicy.
	retry     retryPolicy
	baseURL   string
	apiKey    string
	userAgent string
	headers   map[string]string
	model     string
	spec      wire.Spec
	effort    string
	reasoning bool
	media     mediaReader

	// What the server has told this model about itself. Each is learned from
	// one rejected request and kept, so the next request is right the first
	// time instead of being rejected again.
	mu sync.Mutex
	// budgetThinking asks for thinking with a token budget, for a model that
	// predates adaptive thinking.
	budgetThinking bool
	// outputCap is the model's output limit, when it is below
	// defaultMessagesMaxTokens.
	outputCap tokens.Count
	// dropMismatched asks the server to drop thinking blocks it no longer
	// accepts instead of rejecting the request; see isBoundThinkingError.
	dropMismatched bool
}

// defaultMessagesMaxTokens is the output budget of a streamed turn. The API
// requires one; a model with a lower limit reports it, and kon adopts it.
const defaultMessagesMaxTokens tokens.Count = 32_000

// minThinkingBudget is the smallest budget a model with budgeted thinking
// accepts.
const minThinkingBudget tokens.Count = 1024

// thinkingBindingBeta lets a request set thinking.block_binding, which is
// what asks the server to drop thinking blocks whose recorded conversation no
// longer matches. The header alone changes nothing.
const thinkingBindingBeta = "thinking-binding-controls-2026-08-01"

func newMessagesModel(model Spec, spec wire.Spec, media mediaReader) (*messagesModel, error) {
	baseURL, err := spec.BaseURL(model.BaseURL)
	if err != nil {
		return nil, fmt.Errorf("model %q: %w", model.Name, err)
	}
	return &messagesModel{
		client:    &http.Client{},
		retry:     defaultRetryPolicy,
		baseURL:   baseURL,
		apiKey:    model.APIKey,
		userAgent: model.UserAgent,
		headers:   model.Headers,
		model:     model.ModelID,
		spec:      spec,
		effort:    model.ReasoningEffort,
		reasoning: model.Reasoning,
		media:     media,
	}, nil
}

// Request bodies.

type messagesRequest struct {
	Model        string                `json:"model"`
	MaxTokens    tokens.Count          `json:"max_tokens"`
	System       []messagesBlock       `json:"system,omitempty"`
	Messages     []messagesMessage     `json:"messages"`
	Tools        []messagesTool        `json:"tools,omitempty"`
	Thinking     *messagesThinking     `json:"thinking,omitempty"`
	OutputConfig *messagesOutputConfig `json:"output_config,omitempty"`
	Stream       bool                  `json:"stream"`
}

type messagesMessage struct {
	Role    string          `json:"role"`
	Content []messagesBlock `json:"content"`
}

// messagesBlock is one content block of any type; each type fills its own
// fields and omitempty keeps the rest off the wire.
type messagesBlock struct {
	Type string `json:"type"`
	Text string `json:"text,omitempty"`
	// Thinking is a pointer because a thinking block whose text the server
	// omitted must still go back with an empty string.
	Thinking  *string `json:"thinking,omitempty"`
	Signature string  `json:"signature,omitempty"`
	// Data is a redacted_thinking block's opaque payload.
	Data      string          `json:"data,omitempty"`
	ID        string          `json:"id,omitempty"`
	Name      string          `json:"name,omitempty"`
	Input     json.RawMessage `json:"input,omitempty"`
	ToolUseID string          `json:"tool_use_id,omitempty"`
	Content   []messagesBlock `json:"content,omitempty"`
	IsError   bool            `json:"is_error,omitempty"`
	Source    *messagesSource `json:"source,omitempty"`
	// CacheControl marks a prompt cache breakpoint; see withCacheBreakpoints.
	CacheControl *messagesCacheControl `json:"cache_control,omitempty"`
}

// messagesSource is the inline base64 body of an image or document block.
type messagesSource struct {
	Type      string `json:"type"`
	MediaType string `json:"media_type"`
	Data      string `json:"data"`
}

type messagesCacheControl struct {
	Type string `json:"type"`
}

type messagesTool struct {
	Name        string          `json:"name"`
	Description string          `json:"description,omitempty"`
	InputSchema json.RawMessage `json:"input_schema"`
}

type messagesThinking struct {
	Type string `json:"type"`
	// Display asks for readable reasoning; newer models omit it by default,
	// which would leave kon's thinking view empty.
	Display      string       `json:"display,omitempty"`
	BudgetTokens tokens.Count `json:"budget_tokens,omitempty"`
	// BlockBinding is set only with thinkingBindingBeta.
	BlockBinding *messagesBlockBinding `json:"block_binding,omitempty"`
}

type messagesBlockBinding struct {
	PrefixMismatchBehavior string `json:"prefix_mismatch_behavior"`
}

type messagesOutputConfig struct {
	Effort string `json:"effort"`
}

// thinkingOptions is what an assistant message's reasoning part keeps in its
// provider_options: the proof the API needs to accept the block back.
type thinkingOptions struct {
	Signature string `json:"signature,omitempty"`
	// Redacted is a redacted_thinking block's payload, which has no text.
	Redacted string `json:"redacted,omitempty"`
}

func decodeThinkingOptions(raw json.RawMessage) thinkingOptions {
	var options thinkingOptions
	if len(raw) > 0 {
		_ = json.Unmarshal(raw, &options)
	}
	return options
}

// toMessagesRequest maps the durable conversation onto the Messages API.
// System messages become the top-level system prompt. A tool result becomes
// a tool_result block in a user turn, and consecutive turns of one role merge
// into a single turn: every result of a parallel batch belongs together, and a
// steering message that follows them joins that turn as trailing text.
func toMessagesRequest(messages []session.Message, media mediaReader) ([]messagesBlock, []messagesMessage) {
	var system []messagesBlock
	var out []messagesMessage
	add := func(role string, blocks []messagesBlock) {
		if len(blocks) == 0 {
			return
		}
		if n := len(out); n > 0 && out[n-1].Role == role {
			out[n-1].Content = append(out[n-1].Content, blocks...)
			return
		}
		out = append(out, messagesMessage{Role: role, Content: blocks})
	}
	for _, message := range messages {
		switch message.Role {
		case session.RoleSystem:
			if text := message.Text(); text != "" {
				system = append(system, messagesBlock{Type: "text", Text: text})
			}
		case session.RoleUser:
			add("user", contentBlocks(message, media))
		case session.RoleTool:
			id, _ := message.ToolResult()
			add("user", []messagesBlock{{Type: "tool_result", ToolUseID: id.String(), Content: contentBlocks(message, media), IsError: message.IsError}})
		case session.RoleAssistant:
			add("assistant", assistantBlocks(message))
		}
	}
	return system, out
}

// contentBlocks renders a user message or tool result: text as text blocks,
// images as image blocks, and PDFs as document blocks. The Messages API takes
// no audio or video, so those, like media the model does not accept, become
// placeholders.
func contentBlocks(message session.Message, media mediaReader) []messagesBlock {
	var blocks []messagesBlock
	for _, part := range message.Parts {
		switch {
		case part.Type == session.PartText && part.Text != "":
			blocks = append(blocks, messagesBlock{Type: "text", Text: part.Text})
		case part.Type == session.PartToolResult && part.ToolOutput != "":
			blocks = append(blocks, messagesBlock{Type: "text", Text: part.ToolOutput})
		case part.Type == session.PartMedia:
			data, placeholder := media.load(part, session.ModalityImage, session.ModalityPDF)
			if data == nil {
				blocks = append(blocks, messagesBlock{Type: "text", Text: placeholder})
				continue
			}
			kind := "image"
			if part.Modality() == session.ModalityPDF {
				kind = "document"
			}
			blocks = append(blocks, messagesBlock{Type: kind, Source: &messagesSource{Type: "base64", MediaType: part.MediaMIME, Data: base64.StdEncoding.EncodeToString(data)}})
		}
	}
	return blocks
}

// assistantBlocks renders an assistant message in its original order.
// Thinking goes back unchanged with its signature, which the API requires; a
// reasoning part without one, written by another provider or cut off before
// its signature arrived, cannot be sent and is left out.
func assistantBlocks(message session.Message) []messagesBlock {
	var blocks []messagesBlock
	for _, part := range message.Parts {
		switch part.Type {
		case session.PartReasoning:
			options := decodeThinkingOptions(part.ProviderOptions)
			switch {
			case options.Redacted != "":
				blocks = append(blocks, messagesBlock{Type: "redacted_thinking", Data: options.Redacted})
			case options.Signature != "":
				text := part.Text
				blocks = append(blocks, messagesBlock{Type: "thinking", Thinking: &text, Signature: options.Signature})
			}
		case session.PartText:
			if part.Text != "" {
				blocks = append(blocks, messagesBlock{Type: "text", Text: part.Text})
			}
		case session.PartToolCall:
			input := part.ToolInput
			if !json.Valid(input) {
				input = json.RawMessage(`{}`)
			}
			blocks = append(blocks, messagesBlock{Type: "tool_use", ID: part.ToolCallID.String(), Name: part.ToolName, Input: input})
		}
	}
	// A turn of nothing but thinking is an interrupted one; the API rejects
	// an assistant turn that ends in thinking, so it is dropped whole.
	for _, block := range blocks {
		if block.Type != "thinking" && block.Type != "redacted_thinking" {
			return blocks
		}
	}
	return nil
}

// withCacheBreakpoints marks the two places the prompt cache should cover:
// the end of the system prompt, which caches the tool roster with it and
// never changes in a session, and the end of the conversation, so the next
// request reads everything this one wrote. Only the latter moves, and it only
// ever moves forward.
func withCacheBreakpoints(system []messagesBlock, messages []messagesMessage) {
	ephemeral := &messagesCacheControl{Type: "ephemeral"}
	if n := len(system); n > 0 {
		system[n-1].CacheControl = ephemeral
	}
	if n := len(messages); n > 0 {
		content := messages[n-1].Content
		if last := len(content) - 1; last >= 0 && content[last].Type != "thinking" && content[last].Type != "redacted_thinking" {
			content[last].CacheControl = ephemeral
		}
	}
}

func toMessagesTools(tools []session.ToolDefinition) []messagesTool {
	out := make([]messagesTool, 0, len(tools))
	for _, tool := range tools {
		out = append(out, messagesTool{Name: tool.Name, Description: tool.Description, InputSchema: tool.Parameters})
	}
	return out
}

// request builds a payload. maxTokens is the output budget; thinking follows
// what the model has taught this backend, so it depends on the budget too.
func (m *messagesModel) request(messages []session.Message, tools []session.ToolDefinition, maxTokens tokens.Count) messagesRequest {
	m.mu.Lock()
	budgetThinking, outputCap, dropMismatched := m.budgetThinking, m.outputCap, m.dropMismatched
	m.mu.Unlock()
	if outputCap > 0 {
		maxTokens = min(maxTokens, outputCap)
	}
	system, wireMessages := toMessagesRequest(messages, m.media)
	withCacheBreakpoints(system, wireMessages)
	payload := messagesRequest{Model: m.model, MaxTokens: maxTokens, System: system, Messages: wireMessages, Stream: true}
	if len(tools) > 0 {
		payload.Tools = toMessagesTools(tools)
	}
	switch {
	case !m.reasoning:
	case !budgetThinking:
		payload.Thinking = &messagesThinking{Type: "adaptive", Display: "summarized"}
	case maxTokens/2 >= minThinkingBudget:
		// The budget must stay below max_tokens, leaving room to answer.
		payload.Thinking = &messagesThinking{Type: "enabled", BudgetTokens: maxTokens / 2}
	}
	if dropMismatched && !budgetThinking {
		// Only models with adaptive thinking bind blocks to a conversation.
		// They think by default, so a model configured without reasoning
		// still returns bound blocks, and asking for adaptive thinking
		// explicitly changes nothing but where the binding can be set.
		if payload.Thinking == nil {
			payload.Thinking = &messagesThinking{Type: "adaptive"}
		}
		payload.Thinking.BlockBinding = &messagesBlockBinding{PrefixMismatchBehavior: "drop_block"}
	}
	if m.effort != "" {
		payload.OutputConfig = &messagesOutputConfig{Effort: m.effort}
	}
	return payload
}

// Stream runs one streamed generation.
func (m *messagesModel) Stream(ctx context.Context, messages []session.Message, tools []session.ToolDefinition, emit func(Event)) (generation, error) {
	return m.run(ctx, messages, tools, defaultMessagesMaxTokens, emit)
}

// Complete runs one capped generation, forwarding its deltas through emit when
// set. tools, when set, keeps the cached prefix of the streaming turn.
func (m *messagesModel) Complete(ctx context.Context, messages []session.Message, tools []session.ToolDefinition, maxTokens tokens.Count, emit func(Event)) (generation, error) {
	if maxTokens <= 0 {
		maxTokens = defaultMessagesMaxTokens
	}
	if _, hasDeadline := ctx.Deadline(); !hasDeadline {
		var cancel context.CancelFunc
		ctx, cancel = context.WithTimeout(ctx, completeTimeout)
		defer cancel()
	}
	return m.run(ctx, messages, tools, maxTokens, emit)
}

// run sends the request, adapting once to each fact a rejection teaches: an
// output limit below the budget, a model without adaptive thinking, and
// thinking blocks the server no longer accepts. Each is kept for later
// requests.
func (m *messagesModel) run(ctx context.Context, messages []session.Message, tools []session.ToolDefinition, maxTokens tokens.Count, emit func(Event)) (generation, error) {
	for attempt := 0; ; attempt++ {
		payload := m.request(messages, tools, maxTokens)
		response, err := m.stream(ctx, payload, emit)
		if err == nil || attempt >= 3 || !m.learn(err) {
			return response, err
		}
	}
}

// learn records what a rejected request says about the model and reports
// whether a retry could now succeed.
func (m *messagesModel) learn(err error) bool {
	var apiErr *APIError
	if !errors.As(err, &apiErr) || apiErr.Status != http.StatusBadRequest {
		return false
	}
	body := apiErr.Message + " " + apiErr.Body
	m.mu.Lock()
	defer m.mu.Unlock()
	if limit := outputLimit(body); limit > 0 && (m.outputCap == 0 || limit < m.outputCap) {
		m.outputCap = limit
		return true
	}
	if m.reasoning && !m.budgetThinking && isAdaptiveThinkingError(body) {
		m.budgetThinking = true
		return true
	}
	if !m.dropMismatched && isBoundThinkingError(body) {
		m.dropMismatched = true
		return true
	}
	return false
}

// outputLimitPattern finds the model's limit in a rejection such as
// "max_tokens: 32000 > 8192, which is the maximum allowed".
var outputLimitPattern = regexp.MustCompile(`max_tokens: \d+ > (\d+)`)

func outputLimit(body string) tokens.Count {
	match := outputLimitPattern.FindStringSubmatch(body)
	if match == nil {
		return 0
	}
	limit, err := strconv.Atoi(match[1])
	if err != nil || limit <= 0 {
		return 0
	}
	return tokens.Count(limit)
}

// adaptiveThinkingPattern finds a rejection of the thinking type itself, such
// as "thinking.type: Input tag 'adaptive' does not match the expected tags".
// The field path comes first in the API's messages; matching "adaptive"
// anywhere would also catch an error about a field sent alongside it, and switch a model that needs adaptive thinking to a budget
// it rejects, for good.
var adaptiveThinkingPattern = regexp.MustCompile(`thinking\.type:[^\n]*\badaptive\b|\badaptive thinking is not supported\b|\bdoes not support adaptive thinking\b`)

func isAdaptiveThinkingError(body string) bool {
	return adaptiveThinkingPattern.MatchString(body)
}

// isBoundThinkingError reports the rejection of a thinking block whose
// recorded conversation no longer matches the request. kon's compaction keeps
// recent turns verbatim after a summary, which changes what precedes their
// thinking; with prefix_mismatch_behavior "drop_block" the server drops those
// blocks, and every later one, instead. The drop covers one request only, so
// the setting is kept for the rest of the model's life.
func isBoundThinkingError(body string) bool {
	return strings.Contains(body, "bound to a different conversation")
}

// withBeta adds beta to a comma-separated anthropic-beta value, once.
func withBeta(betas, beta string) string {
	for existing := range strings.SplitSeq(betas, ",") {
		if strings.TrimSpace(existing) == beta {
			return betas
		}
	}
	if strings.TrimSpace(betas) == "" {
		return beta
	}
	return betas + "," + beta
}

// stream sends payload, retrying transient failures.
func (m *messagesModel) stream(ctx context.Context, payload messagesRequest, emit func(Event)) (generation, error) {
	return withRetries(ctx, m.retry, emit, func(emit func(Event)) (generation, error) {
		return m.streamOnce(ctx, payload, emit)
	})
}

func (m *messagesModel) streamOnce(ctx context.Context, payload messagesRequest, emit func(Event)) (generation, error) {
	body, err := json.Marshal(payload)
	if err != nil {
		return generation{}, fmt.Errorf("encode messages request: %w", err)
	}
	url := strings.TrimRight(m.baseURL, "/") + "/messages"
	request, err := http.NewRequestWithContext(ctx, http.MethodPost, url, bytes.NewReader(body))
	if err != nil {
		return generation{}, fmt.Errorf("build messages request: %w", err)
	}
	if m.userAgent != "" {
		request.Header.Set("User-Agent", m.userAgent)
	}
	request.Header.Set("Content-Type", "application/json")
	request.Header.Set("Accept", "text/event-stream")
	for key, value := range m.spec.AuthHeaders(m.apiKey) {
		request.Header.Set(key, value)
	}
	// Configured headers come last so a profile can override any of these.
	for key, value := range m.headers {
		request.Header.Set(key, value)
	}
	// Betas a profile configures join the one kon needs rather than replace
	// it: both are feature flags, and dropping kon's would fail the request.
	if payload.Thinking != nil && payload.Thinking.BlockBinding != nil {
		request.Header.Set("anthropic-beta", withBeta(request.Header.Get("anthropic-beta"), thinkingBindingBeta))
	}
	response, err := m.client.Do(request)
	if err != nil {
		return generation{}, fmt.Errorf("messages request: %w", err)
	}
	defer response.Body.Close()
	if response.StatusCode != http.StatusOK {
		return generation{}, responseError(response)
	}
	result, err := decodeMessagesStream(response.Body, emit)
	if err != nil {
		return result, err
	}
	if err := finalizeToolCalls(&result); err != nil {
		return generation{}, err
	}
	return result, nil
}

// Streamed events. Every event names its own type, so the SSE event: line is
// not needed.

type messagesEvent struct {
	Type         string              `json:"type"`
	Index        int                 `json:"index"`
	Message      *messagesStartBody  `json:"message"`
	ContentBlock *messagesStartBlock `json:"content_block"`
	Delta        json.RawMessage     `json:"delta"`
	Usage        *messagesUsage      `json:"usage"`
	Error        *chatError          `json:"error"`
}

type messagesStartBody struct {
	Usage *messagesUsage `json:"usage"`
}

type messagesStartBlock struct {
	Type      string `json:"type"`
	Text      string `json:"text"`
	Thinking  string `json:"thinking"`
	Signature string `json:"signature"`
	Data      string `json:"data"`
	ID        string `json:"id"`
	Name      string `json:"name"`
}

type messagesDelta struct {
	Type        string `json:"type"`
	Text        string `json:"text"`
	Thinking    string `json:"thinking"`
	Signature   string `json:"signature"`
	PartialJSON string `json:"partial_json"`
	StopReason  string `json:"stop_reason"`
}

type messagesUsage struct {
	InputTokens              tokens.Count `json:"input_tokens"`
	OutputTokens             tokens.Count `json:"output_tokens"`
	CacheCreationInputTokens tokens.Count `json:"cache_creation_input_tokens"`
	CacheReadInputTokens     tokens.Count `json:"cache_read_input_tokens"`
}

// merge folds a later report into an earlier one. message_start carries the
// input side and message_delta the final output count; a field a report
// leaves at zero keeps its earlier value.
func (u *messagesUsage) merge(later *messagesUsage) {
	if later == nil {
		return
	}
	for _, pair := range []struct{ dst, src *tokens.Count }{
		{&u.InputTokens, &later.InputTokens}, {&u.OutputTokens, &later.OutputTokens},
		{&u.CacheCreationInputTokens, &later.CacheCreationInputTokens}, {&u.CacheReadInputTokens, &later.CacheReadInputTokens},
	} {
		if *pair.src > 0 {
			*pair.dst = *pair.src
		}
	}
}

// usage converts the report. The API's input_tokens counts only the uncached
// remainder, so the prompt size kon stores is the sum of all three input
// fields, with the cache reads and writes recorded as their shares.
func (u messagesUsage) usage() *session.Usage {
	prompt := u.InputTokens + u.CacheCreationInputTokens + u.CacheReadInputTokens
	if prompt == 0 && u.OutputTokens == 0 {
		return nil
	}
	return &session.Usage{
		PromptTokens: prompt, CompletionTokens: u.OutputTokens, TotalTokens: prompt + u.OutputTokens,
		CachedTokens: u.CacheReadInputTokens, CacheWriteTokens: u.CacheCreationInputTokens,
	}
}

type messagesStreamState struct {
	generation
	// blocks maps a content block's index to its part, and texts collects
	// that part's text: appending to a string per delta would copy the whole
	// answer every time.
	blocks map[int]int
	texts  map[int]*strings.Builder
	usage  messagesUsage
	done   bool
}

// result is the response assembled so far, whether or not the stream ended.
func (state *messagesStreamState) result() generation {
	response := state.generation
	response.Parts = append([]session.Part(nil), state.Parts...)
	for index, text := range state.texts {
		response.Parts[state.blocks[index]].Text = text.String()
	}
	response.Usage = state.usage.usage()
	return response
}

// decodeMessagesStream assembles a response from the SSE stream, forwarding
// text and thinking deltas through emit. A stream cut short returns what had
// arrived with an error, so the partial turn survives.
func decodeMessagesStream(r io.Reader, emit func(Event)) (generation, error) {
	state := &messagesStreamState{blocks: map[int]int{}, texts: map[int]*strings.Builder{}}
	result := state.result
	scanner := bufio.NewScanner(r)
	scanner.Buffer(make([]byte, 0, 64*1024), maxEventSize)
	var data []string
	flush := func() error {
		if len(data) == 0 {
			return nil
		}
		payload := strings.Join(data, "\n")
		data = nil
		return state.apply(payload, emit)
	}
	for scanner.Scan() {
		line := scanner.Text()
		switch {
		case strings.HasPrefix(line, "data:"):
			if value := strings.TrimSpace(line[len("data:"):]); value != "" {
				data = append(data, value)
			}
		case line == "":
			if err := flush(); err != nil {
				return result(), err
			}
			if state.done {
				return result(), nil
			}
		}
	}
	if err := scanner.Err(); err != nil {
		if errors.Is(err, bufio.ErrTooLong) {
			return result(), fmt.Errorf("read messages stream: event exceeded %d bytes: %w", maxEventSize, err)
		}
		return result(), fmt.Errorf("read messages stream: %w", err)
	}
	if err := flush(); err != nil {
		return result(), err
	}
	if !state.done {
		return result(), fmt.Errorf("read messages stream: %w", errStreamClosed)
	}
	return result(), nil
}

// apply folds one event into the response.
func (state *messagesStreamState) apply(payload string, emit func(Event)) error {
	var event messagesEvent
	if err := json.Unmarshal([]byte(payload), &event); err != nil {
		return fmt.Errorf("decode messages stream event: %w", err)
	}
	switch event.Type {
	case "error":
		if event.Error != nil {
			return event.Error.apiError([]byte(payload))
		}
		return &APIError{Body: payload}
	case "message_start":
		if event.Message != nil {
			state.usage.merge(event.Message.Usage)
		}
	case "content_block_start":
		state.startBlock(event.Index, event.ContentBlock, emit)
	case "content_block_delta":
		var delta messagesDelta
		if err := json.Unmarshal(event.Delta, &delta); err != nil {
			return fmt.Errorf("decode messages stream delta: %w", err)
		}
		state.applyDelta(event.Index, delta, emit)
	case "message_delta":
		var delta messagesDelta
		if len(event.Delta) > 0 {
			_ = json.Unmarshal(event.Delta, &delta)
		}
		if delta.StopReason != "" {
			state.Finish = messagesFinishReason(delta.StopReason)
		}
		state.usage.merge(event.Usage)
	case "message_stop":
		state.done = true
	}
	return nil
}

func (state *messagesStreamState) startBlock(index int, block *messagesStartBlock, emit func(Event)) {
	if block == nil {
		return
	}
	var part session.Part
	switch block.Type {
	case "text":
		part = session.Part{Type: session.PartText}
	case "thinking":
		part = session.Part{Type: session.PartReasoning}
	case "redacted_thinking":
		options, _ := json.Marshal(thinkingOptions{Redacted: block.Data})
		part = session.Part{Type: session.PartReasoning, ProviderOptions: options}
	case "tool_use":
		part = session.Part{Type: session.PartToolCall, ToolCallID: typedid.ExternalToolCallID(block.ID), ToolName: block.Name}
	default:
		// A block type kon does not know, such as a server tool's, has
		// nothing it can replay.
		return
	}
	state.blocks[index] = len(state.Parts)
	state.Parts = append(state.Parts, part)
	if part.Type != session.PartToolCall {
		state.texts[index] = &strings.Builder{}
	}
	// Start events usually arrive empty, but carry text when they do not.
	if block.Text != "" {
		state.applyDelta(index, messagesDelta{Type: "text_delta", Text: block.Text}, emit)
	}
	if block.Thinking != "" {
		state.applyDelta(index, messagesDelta{Type: "thinking_delta", Thinking: block.Thinking}, emit)
	}
	if block.Signature != "" {
		state.applyDelta(index, messagesDelta{Type: "signature_delta", Signature: block.Signature}, emit)
	}
}

func (state *messagesStreamState) applyDelta(index int, delta messagesDelta, emit func(Event)) {
	at, ok := state.blocks[index]
	if !ok {
		return
	}
	part := &state.Parts[at]
	switch delta.Type {
	case "text_delta":
		state.appendText(index, delta.Text)
		if emit != nil && delta.Text != "" {
			emit(Event{Text: delta.Text})
		}
	case "thinking_delta":
		state.appendText(index, delta.Thinking)
		if emit != nil && delta.Thinking != "" {
			emit(Event{Text: delta.Thinking, Thinking: true})
		}
	case "signature_delta":
		options := decodeThinkingOptions(part.ProviderOptions)
		options.Signature += delta.Signature
		part.ProviderOptions, _ = json.Marshal(options)
	case "input_json_delta":
		part.ToolInput = append(part.ToolInput, delta.PartialJSON...)
	}
}

func (state *messagesStreamState) appendText(index int, text string) {
	if builder, ok := state.texts[index]; ok {
		builder.WriteString(text)
	}
}

// messagesFinishReason maps a stop reason onto the spellings the rest of kon
// checks for, keeping any other reason as the API sent it.
func messagesFinishReason(reason string) session.FinishReason {
	switch reason {
	case "end_turn", "stop_sequence":
		return "stop"
	case "tool_use":
		return "tool_calls"
	case "max_tokens", "model_context_window_exceeded":
		return session.FinishLength
	}
	// refusal already matches session.FinishRefusal.
	return session.FinishReason(reason)
}
