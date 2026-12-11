package codetools

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"os"
	"strconv"
	"strings"
	"unicode/utf8"

	"kon.kitsu.red/core/session"
	"kon.kitsu.red/core/tool"
)

const (
	maxReadBytes = 1024 * 1024
	maxReadLines = 2000
)

// readTool reads a bounded window of a UTF-8 text file with line numbers, or
// loads a media file whole for models that accept it.
type readTool struct{}

type readArgs struct {
	Path   string `json:"path"`
	Offset int    `json:"offset"`
	Limit  int    `json:"limit"`
}

type readDetails struct {
	LineCount int  `json:"line_count"`
	EmptyFile bool `json:"empty_file,omitempty"`
}

func (readTool) Definition() session.ToolDefinition {
	return session.ToolDefinition{
		Name:        "read",
		Description: "Read a UTF-8 text file with one-based line offsets, or load a media file whole for models that accept it: " + formatsOf(session.Modalities()) + ".",
		Parameters:  json.RawMessage(`{"type":"object","properties":{"path":{"type":"string"},"offset":{"type":"integer","minimum":1},"limit":{"type":"integer","minimum":1,"maximum":2000}},"required":["path"],"additionalProperties":false}`),
	}
}

// Summarize renders the request line: the path relative to cwd, plus the
// offset when the model started reading mid-file.
func (readTool) Summarize(raw json.RawMessage, cwd string) string {
	args := readArgs{Offset: 1}
	if err := json.Unmarshal(raw, &args); err != nil {
		return FallbackSummary(raw)
	}
	summary := prettyPath(args.Path, cwd)
	if args.Offset > 1 {
		summary += fmt.Sprintf(" from line %d", args.Offset)
	}
	return summary
}

// Describe renders the call: successful reads collapse to a line count and
// carry no body, so file contents never reach the transcript. Older sessions
// without details still derive the count from numbered rows.
func (t readTool) Describe(raw json.RawMessage, result string, failed bool, details json.RawMessage, cwd string) Display {
	summary := t.Summarize(raw, cwd)
	if failed {
		return failureDisplay(summary, result)
	}
	note := ""
	var meta readDetails
	if len(details) > 0 && json.Unmarshal(details, &meta) == nil && meta.LineCount > 0 {
		switch {
		case meta.EmptyFile:
			note = "empty file"
		case meta.LineCount == 1:
			note = "1 line"
		default:
			note = fmt.Sprintf("%d lines", meta.LineCount)
		}
	} else {
		note = readNote(result)
	}
	if note == "" {
		lines, more := tailLines(result, maxToolLines)
		return Display{State: StateDone, Summary: summary, Lines: lines, More: more}
	}
	return Display{State: StateDone, Summary: summary, Note: note}
}

// readNote summarizes a successful text read by its line count from the
// numbered rows the tool renders. Rows look like "    12  text"; a trailing
// "… N more lines" marks truncated output. An empty note means the result
// could not be summarized (an offset notice, say) and is shown as-is.
func readNote(text string) string {
	lines := strings.Split(text, "\n")
	extra := 0
	if last := lines[len(lines)-1]; strings.HasPrefix(last, "…") && strings.HasSuffix(last, "more lines") {
		fields := strings.Fields(last)
		if len(fields) >= 2 {
			if count, err := strconv.Atoi(strings.TrimPrefix(fields[1], "…")); err == nil {
				extra = count
				lines = lines[:len(lines)-1]
			}
		}
	}
	if len(lines) == 0 {
		return ""
	}
	lastRow := lines[len(lines)-1]
	if len(lastRow) < 6 {
		return ""
	}
	number, err := strconv.Atoi(strings.TrimSpace(lastRow[:6]))
	if err != nil {
		return ""
	}
	if number == 1 && extra == 0 && len(lastRow) <= 8 {
		return "empty file"
	}
	total := number + extra
	if total == 1 {
		return "1 line"
	}
	return fmt.Sprintf("%d lines", total)
}

func (t readTool) Run(_ context.Context, env tool.Env, raw json.RawMessage) (tool.Result, error) {
	args := readArgs{Offset: 1, Limit: maxReadLines}
	if err := decodeArgs(raw, &args); err != nil {
		return tool.Result{}, err
	}
	path, err := env.Resolve(args.Path)
	if err != nil {
		return tool.Result{}, err
	}
	// Open once so the size check and the read see the same file, and refuse
	// non-regular files (FIFOs, devices) rather than hanging or exhausting
	// memory. A file larger than any mode can accept is rejected from its size
	// and a short prefix, never loaded whole: the prefix still carries the
	// format's magic, so an oversized video is named as such rather than as an
	// oversized text file.
	f, err := os.Open(path)
	if err != nil {
		return tool.Result{}, err
	}
	defer f.Close()
	info, err := f.Stat()
	if err != nil {
		return tool.Result{}, err
	}
	if info.IsDir() {
		return tool.Result{}, fmt.Errorf("read %s: is a directory", path)
	}
	if !info.Mode().IsRegular() {
		return tool.Result{}, fmt.Errorf("%s is not a regular file", path)
	}
	if info.Size() > maxMediaBytes {
		prefix, err := readPrefix(f, 512)
		if err != nil {
			return tool.Result{}, err
		}
		return tool.Result{}, rejectOversize(path, prefix, env.Inputs)
	}
	// Read once and route by content, not extension: any real image is an
	// image whatever it is named (or not named), and binary data never reaches
	// the text limits or the UTF-8 check with a confusing message.
	b, err := io.ReadAll(io.LimitReader(f, maxMediaBytes+1))
	if err != nil {
		return tool.Result{}, err
	}
	if len(b) > maxMediaBytes {
		return tool.Result{}, rejectOversize(path, b[:min(len(b), 512)], env.Inputs)
	}
	switch mime, format := sniffMedia(b); {
	case format != "":
		return tool.Result{}, unsupported(path, mime, format, env.Inputs)
	case mime != "":
		return mediaResult(path, b, mime, env)
	}
	return readText(args, b)
}

// rejectOversize returns the error for a file too large for any read mode,
// naming it as unsupported media when its prefix is a known-but-unsendable
// format and as an oversized text file otherwise.
func rejectOversize(path string, prefix []byte, inputs []session.Modality) error {
	switch mime, format := sniffMedia(prefix); {
	case format != "":
		return unsupported(path, mime, format, inputs)
	case mime != "":
		return fmt.Errorf("%s is larger than %d bytes", path, mediaKinds[session.ModalityOf(mime)].limit)
	}
	return fmt.Errorf("file is larger than %d bytes", maxReadBytes)
}

// readPrefix reads at most n leading bytes from r.
func readPrefix(r io.Reader, n int) ([]byte, error) {
	buf := make([]byte, n)
	read, err := io.ReadFull(r, buf)
	if err != nil && !errors.Is(err, io.EOF) && !errors.Is(err, io.ErrUnexpectedEOF) {
		return nil, err
	}
	return buf[:read], nil
}

// mediaResult attaches the whole file as a media part. Offset and limit do
// not apply to binary content. A model that does not accept the modality gets
// a text notice instead of the bytes, so it can react rather than retry.
func mediaResult(path string, b []byte, mime string, env tool.Env) (tool.Result, error) {
	modality := session.ModalityOf(mime)
	kind := mediaKinds[modality]
	if len(b) > kind.limit {
		return tool.Result{}, fmt.Errorf("%s is larger than %d bytes", path, kind.limit)
	}
	if !env.Accepts(modality) {
		return tool.Result{Content: fmt.Sprintf("%s is %s; the active model does not accept %s input, so its contents cannot be inspected. Treat it as an opaque binary file.", path, kind.noun, modality)}, nil
	}
	return tool.Result{
		Content: fmt.Sprintf("loaded %s %s (%s, %d bytes)", modality, path, mime, len(b)),
		Media:   []tool.Media{{Data: b, MIME: mime}},
	}, nil
}

// readText renders the numbered line window of a UTF-8 text file.
func readText(args readArgs, b []byte) (tool.Result, error) {
	if args.Offset < 1 || args.Limit < 1 || args.Limit > maxReadLines {
		return tool.Result{}, errors.New("offset must be at least 1 and limit must be between 1 and 2000")
	}
	if len(b) > maxReadBytes {
		return tool.Result{}, fmt.Errorf("file is larger than %d bytes", maxReadBytes)
	}
	if bytes.IndexByte(b, 0) >= 0 || !utf8.Valid(b) {
		return tool.Result{}, errors.New("file is not UTF-8 text")
	}
	lines := strings.Split(string(b), "\n")
	start := args.Offset - 1
	if start >= len(lines) {
		return tool.Result{Content: fmt.Sprintf("(offset %d is beyond end of file; %d lines)", args.Offset, len(lines))}, nil
	}
	end := min(start+args.Limit, len(lines))
	var out strings.Builder
	for i := start; i < end; i++ {
		fmt.Fprintf(&out, "%6d  %s", i+1, lines[i])
		if i+1 < end {
			out.WriteByte('\n')
		}
	}
	if end < len(lines) {
		fmt.Fprintf(&out, "\n… %d more lines", len(lines)-end)
	}
	details, _ := json.Marshal(readDetails{LineCount: len(lines), EmptyFile: len(b) == 0})
	return tool.Result{Content: out.String(), Details: details}, nil
}
