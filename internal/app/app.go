// Package app owns the live session, selected model, and agent runner.
package app

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"sync"
	"sync/atomic"

	"kon.kitsu.red/core/agent"
	"kon.kitsu.red/core/provider"
	"kon.kitsu.red/core/session"
	"kon.kitsu.red/core/tokens"
	"kon.kitsu.red/core/tool"
	"kon.kitsu.red/core/typedid"
	"kon.kitsu.red/internal/buildinfo"
	"kon.kitsu.red/internal/catalog"
	"kon.kitsu.red/internal/codetools"
	"kon.kitsu.red/internal/config"
	"kon.kitsu.red/internal/contextfiles"
	"kon.kitsu.red/internal/login"
	"kon.kitsu.red/internal/prompt"
	"kon.kitsu.red/internal/sessions"
)

var (
	ErrBusy     = errors.New("agent is busy")
	ErrClosed   = errors.New("app is closed")
	ErrNotReady = errors.New("model is not configured")
	ErrNoEffort = errors.New("model has no reasoning effort levels")
	// ErrReadOnly refuses a change to a session followed while another kon
	// has it open; see TakeOver.
	ErrReadOnly = errors.New("session is read-only while it is open in another session")
	// ErrIncognito refuses to open a saved session from an incognito
	// runtime, which would go on writing to it.
	ErrIncognito = errors.New("an incognito session cannot resume saved sessions")
)

type Model struct {
	Name          string
	ConnectionID  string
	DisplayName   string
	WireFormat    string
	ExternalID    string
	ContextWindow tokens.Count
	Inputs        []session.Modality
	// OutputPrice is what the model charges per million output tokens, in US
	// dollars, or zero when it is unpriced. It prices a response while it
	// streams, before the provider reports its usage.
	OutputPrice float64
	// ReasoningEfforts lists the levels Shift+Tab cycles through; empty means
	// the model has no reasoning control.
	ReasoningEfforts []string
	// ReasoningEffort is the selected effort; empty means the provider default.
	ReasoningEffort string
	Source          string
}

type Phase string

const (
	PhaseNeedsConfiguration Phase = "needs_configuration"
	PhaseReady              Phase = "ready"
	PhaseRunning            Phase = "running"
	// PhaseFollowing shows a session another kon has open, read-only, until
	// TakeOver makes this runtime its writer.
	PhaseFollowing Phase = "following"
	PhaseClosed    Phase = "closed"
)

type State struct {
	Active  Model
	Phase   Phase
	Problem error
}

func (s State) Ready() bool     { return s.Phase == PhaseReady }
func (s State) Following() bool { return s.Phase == PhaseFollowing }

type Runtime struct {
	mu sync.Mutex

	config         config.Config
	paths          config.Paths
	cwd            string
	catalogOnce    sync.Once
	catalog        atomic.Pointer[catalog.Service]
	providerModels map[string][]login.Model

	active modelSpec
	store  *session.Store
	// view replaces store while following a session another kon has open.
	view       *session.View
	runner     *agent.Runner
	problem    error
	cleanupErr error
	phase      Phase
	runCancel  context.CancelFunc
	runDone    chan struct{}
	sideCancel context.CancelFunc
	sideDone   chan struct{}
	// jobs supervises each open store's background commands. A store gets its
	// supervisor with its first runner and loses it, killing whatever still
	// runs, when the store closes. notices carries their exit notices to the
	// frontend.
	jobs    map[*session.Store]*codetools.Jobs
	notices chan string
	// subagents counts the usage of the live session's subagents, for the
	// session it was made for.
	subagents *sessions.Subagents

	// pinned keeps the active model across a resume instead of restoring the
	// session's recorded one, and effort, when set, replaces the saved
	// effort. Both come from Options and are never written to the config.
	pinned bool
	effort string
	// incognito keeps every session this runtime creates in memory only.
	incognito bool
	// basePrompt replaces kon's built-in instructions in new sessions' system
	// prompts when it is not empty.
	basePrompt string
	// instructions are added after the discovered context files in new
	// sessions' system prompts.
	instructions []contextfiles.File

	createSession func() (*session.Store, error)
	openSession   func(string) (*session.Store, error)
	// createRunner puts a model to work in a store: it builds the runner and
	// records the model change, so the log names the model behind each reply.
	// Rebuilding a runner for the model already recorded uses buildRunner.
	createRunner func(modelSpec, *session.Store) (*agent.Runner, error)
}

// modelSpec is a model ready to run: its profile as configured, completed with
// catalog capabilities for a derived model, and the reasoning effort chosen at
// runtime. The effort stays out of config.Model because it is never written
// per model.
type modelSpec struct {
	config.Model
	effort string
	// resolved reports whether catalog capabilities have been applied. An
	// explicit profile is complete as written; a derived one waits for the
	// catalog, which startup never loads.
	resolved bool
}

// providerSpec is what the backend needs to reach and shape requests for the model.
func (m modelSpec) providerSpec() provider.Spec {
	return provider.Spec{
		Name: m.Name, Format: m.WireFormat(), ModelID: m.ModelID,
		BaseURL: m.BaseURL, APIKey: m.APIKey, Headers: m.Headers, UserAgent: buildinfo.UserAgent(),
		Inputs: m.Inputs, Reasoning: m.Reasoning, ReasoningEffort: m.effort,
		Pricing: provider.Pricing(m.Cost),
	}
}

// limits sizes the runner's context for the model under compaction's budgets.
func (m modelSpec) limits(compaction config.Compaction) agent.Limits {
	return agent.Limits{
		ContextWindow:    m.ContextWindowTokens,
		OutputLimit:      m.MaxOutputTokens,
		ReserveTokens:    compaction.ReserveTokens,
		KeepRecentTokens: compaction.KeepRecentTokens,
	}
}

func New(cfg config.Config, paths config.Paths, cwd, version string) (*Runtime, error) {
	return Start(cfg, paths, cwd, version, Options{})
}

// NewResumedID starts a runtime attached to a specific session ID. The named
// session must already exist for cwd.
func NewResumedID(cfg config.Config, paths config.Paths, cwd, version string, id typedid.SessionID) (*Runtime, error) {
	return Start(cfg, paths, cwd, version, Options{Resume: true, SessionID: id})
}

// Options choose how a runtime starts.
type Options struct {
	// Resume opens the session named by SessionID, or the newest one for cwd
	// when it is zero. With no sessions at all a new one starts.
	Resume    bool
	SessionID typedid.SessionID
	// Model and Effort replace the configured default model and saved
	// reasoning effort for this runtime only, and are never written to the
	// config. A resumed session switches to Model instead of restoring the one
	// it recorded.
	Model  string
	Effort string
	// Parent records the session that started this one as a subagent. It
	// applies only to a new session.
	Parent typedid.SessionID
	// Incognito keeps every session in memory: nothing is saved, and no saved
	// session can be resumed.
	Incognito bool
	// SystemPrompt replaces kon's built-in instructions in the system prompt
	// of every new session this runtime creates. Context files and the
	// working directory are still appended. A resumed session keeps the
	// prompt it was created with.
	SystemPrompt string
	// Instructions are added to every new session's system prompt as if they
	// were AGENTS.md files, after the discovered ones and in order, so they
	// read as the most specific. They load even when context files are off.
	// One with a Path is read again from that file for each new session; one
	// without is inline text.
	Instructions []contextfiles.File
}

// Start builds a runtime on a new or resumed session.
func Start(cfg config.Config, paths config.Paths, cwd, version string, opts Options) (*Runtime, error) {
	if opts.Incognito && opts.Resume {
		return nil, ErrIncognito
	}
	name := cfg.DefaultModel
	if opts.Model != "" {
		if _, ok := cfg.ResolveModel(opts.Model); !ok {
			return nil, fmt.Errorf("unknown model %q", opts.Model)
		}
		name = opts.Model
	}
	r := &Runtime{config: cfg, paths: paths, cwd: cwd, providerModels: loadProviderModels(paths.ProviderModels), pinned: opts.Model != "", effort: opts.Effort,
		incognito: opts.Incognito, basePrompt: opts.SystemPrompt, instructions: opts.Instructions, jobs: map[*session.Store]*codetools.Jobs{}, notices: make(chan string, 64)}
	r.createSession = func() (*session.Store, error) {
		prompt, err := r.systemPrompt()
		if err != nil {
			return nil, err
		}
		if opts.Incognito {
			return sessions.NewIncognito(cwd, version, prompt)
		}
		return sessions.New(paths.Sessions, cwd, version, prompt, opts.Parent)
	}
	r.openSession = session.Open
	r.createRunner = func(profile modelSpec, store *session.Store) (*agent.Runner, error) {
		runner, err := r.buildRunner(profile, store)
		if err != nil {
			return nil, err
		}
		if err := r.recordModel(profile, store); err != nil {
			return nil, err
		}
		return runner, nil
	}

	// A derived model has no levels until its catalog entry resolves, so its
	// saved effort is applied again by resolveActive.
	r.active, _ = r.configuredSpec(name)

	var target opened
	var err error
	if opts.Resume {
		target, err = r.openTarget(opts.SessionID)
	} else {
		target, err = r.prepareSession(r.active)
	}
	if err != nil {
		return nil, err
	}
	r.install(target)
	if opts.Effort != "" {
		if err := r.checkEffort(opts.Effort); err != nil {
			_ = r.Close()
			return nil, err
		}
	}
	return r, nil
}

// checkEffort refuses a requested effort the active model does not list,
// rather than quietly running at the provider default. A derived model learns
// its levels from the catalog, so asking for an effort waits for it to load.
func (r *Runtime) checkEffort(effort string) error {
	if r.phase != PhaseReady {
		return nil
	}
	if err := r.resolveActive(); err != nil {
		return err
	}
	if r.active.effort == effort {
		return nil
	}
	levels := "none"
	if len(r.active.ReasoningEfforts) > 0 {
		levels = strings.Join(r.active.ReasoningEfforts, ", ")
	}
	return fmt.Errorf("model %q has no reasoning effort %q (levels: %s)", r.active.Name, effort, levels)
}

// buildRunner builds the runner for a model in a store without recording
// anything, for a model the store already names as its latest.
func (r *Runtime) buildRunner(profile modelSpec, store *session.Store) (*agent.Runner, error) {
	client, err := provider.New(profile.providerSpec(), store.ReadMedia)
	if err != nil {
		return nil, err
	}
	jobs, err := r.jobsFor(store)
	if err != nil {
		return nil, err
	}
	return agent.New(agent.Config{
		Limits:   profile.limits(r.config.Compaction),
		Provider: client,
		Store:    store,
		Tools:    tool.NewExecutor(codetools.Registry(jobs), r.cwd, profile.Inputs),
	}), nil
}

// jobsFor returns the store's job supervisor, starting it on first use. Every
// runner built for a store shares it, so a model switch keeps its jobs.
func (r *Runtime) jobsFor(store *session.Store) (*codetools.Jobs, error) {
	if jobs, ok := r.jobs[store]; ok {
		return jobs, nil
	}
	dir := sessions.JobsDir(store)
	if dir == "" {
		// An incognito session leaves no files behind, but the agent reads
		// job output with ordinary commands, so its jobs get a private
		// temporary directory that closeStore removes.
		scratch, err := os.MkdirTemp("", "kon-incognito-*")
		if err != nil {
			return nil, fmt.Errorf("create incognito jobs directory: %w", err)
		}
		dir = scratch
	}
	if r.jobs == nil {
		r.jobs = map[*session.Store]*codetools.Jobs{}
	}
	notices := r.notices
	jobs := codetools.NewJobs(dir, store.ID().String(), r.incognito, r.konDir(), func(notice string) {
		// A frontend that is not listening, like kon run, must not stall the
		// job's goroutine; the job's files still record how it ended.
		select {
		case notices <- notice:
		default:
		}
	})
	r.jobs[store] = jobs
	return jobs, nil
}

// konDir is the directory the shell tool puts first on PATH so that `kon`
// runs this executable. Without a data directory, or where no link can be
// made, the executable's own directory does the same less cleanly; failing
// that, PATH is left alone.
func (r *Runtime) konDir() string {
	executable, err := os.Executable()
	if err != nil {
		return ""
	}
	if r.paths.DataDir != "" {
		if dir, err := codetools.KonDir(r.paths.DataDir, executable); err == nil {
			return dir
		}
	}
	return filepath.Dir(executable)
}

// closeStore stops the store's jobs and then closes it.
func (r *Runtime) closeStore(store *session.Store) error {
	var err error
	if jobs, ok := r.jobs[store]; ok {
		jobs.Close()
		delete(r.jobs, store)
		if sessions.JobsDir(store) == "" {
			if removeErr := os.RemoveAll(jobs.Dir()); removeErr != nil {
				err = fmt.Errorf("remove incognito jobs directory: %w", removeErr)
			}
		}
	}
	return errors.Join(err, store.Close())
}

// Notices delivers a notice whenever a background job exits on its own. The
// agent should hear about it: the frontend passes it on as steering while a
// run is in flight, or starts a run with it when idle.
func (r *Runtime) Notices() <-chan string { return r.notices }

// Jobs lists the live session's background jobs, newest first.
func (r *Runtime) Jobs() []codetools.Job {
	r.mu.Lock()
	defer r.mu.Unlock()
	if r.store == nil {
		return nil
	}
	return r.jobs[r.store].List()
}

// KillJob stops one of the live session's running jobs.
func (r *Runtime) KillJob(id int) error {
	r.mu.Lock()
	defer r.mu.Unlock()
	jobs, ok := r.jobs[r.store]
	if r.store == nil || !ok {
		return fmt.Errorf("job %d is not running", id)
	}
	return jobs.Kill(id)
}

// OpenSubagent opens a subagent's session, which runs in this workspace,
// to follow it read-only as the subagent writes it.
func (r *Runtime) OpenSubagent(id typedid.SessionID) (*session.View, error) {
	summary, err := sessions.Find(r.paths.Sessions, r.cwd, id)
	if err != nil {
		return nil, err
	}
	return session.OpenView(summary.Path)
}

// SubagentUsage adds up what the live session's subagents, and theirs in
// turn, have used so far. It reads their session files, only what they
// appended since the last call, and does so outside the runtime's lock.
func (r *Runtime) SubagentUsage() session.Usage {
	r.mu.Lock()
	var id typedid.SessionID
	var path string
	switch {
	case r.view != nil:
		id, path = r.view.ID(), r.view.Path()
	case r.store != nil:
		id, path = r.store.ID(), r.store.Path()
	}
	// An incognito session's subagents are incognito too and write nothing.
	if id.IsZero() || r.incognito {
		r.mu.Unlock()
		return session.Usage{}
	}
	if r.subagents == nil || r.subagents.Session() != id {
		r.subagents = sessions.NewSubagents(path, id)
	}
	subagents := r.subagents
	r.mu.Unlock()
	return subagents.Usage()
}

// RunningJobs reports how many of the live session's background jobs are
// still running.
func (r *Runtime) RunningJobs() int {
	r.mu.Lock()
	defer r.mu.Unlock()
	if r.store == nil {
		return 0
	}
	return r.jobs[r.store].Running()
}

// recordModel appends the model change that names profile as the model now
// answering in store.
func (r *Runtime) recordModel(profile modelSpec, store *session.Store) error {
	selection := session.ModelSelection{Name: profile.Name, WireFormat: string(profile.WireFormat()), ExternalID: typedid.ExternalModelID(profile.ModelID)}
	if _, explicit := r.config.Model(profile.Name); !explicit {
		if id, _, ok := strings.Cut(profile.Name, "/"); ok {
			if connection, found := r.config.Provider(id); found {
				selection.ConnectionID = connection.ID
			}
		}
	}
	_, err := store.AppendModelChange(selection)
	return err
}

// opened is a session ready to install: its store, the model that will answer
// in it, and that model's runner, or the problem that keeps it from running.
// A session another kon has open is opened as a view instead, with no store or
// runner.
type opened struct {
	store   *session.Store
	view    *session.View
	runner  *agent.Runner
	profile modelSpec
	problem error
}

// install makes an opened session and its model the live ones. The caller
// closes any session it replaces; see swap.
func (r *Runtime) install(o opened) {
	r.store, r.view, r.runner, r.problem = o.store, o.view, o.runner, o.problem
	r.active = o.profile
	switch {
	case o.view != nil:
		r.phase = PhaseFollowing
	case o.problem != nil:
		r.phase = PhaseNeedsConfiguration
	default:
		r.phase = PhaseReady
	}
}

// swap installs a fully opened replacement and only then closes the session it
// replaces, so a failure to open leaves the current session usable.
func (r *Runtime) swap(o opened) {
	previous := r.store
	r.install(o)
	if previous != nil {
		r.cleanupErr = errors.Join(r.cleanupErr, r.closeStore(previous))
	}
}

// openTarget opens the session to resume. With a zero id it resumes the newest
// session for cwd; with no sessions at all it starts a fresh one.
func (r *Runtime) openTarget(id typedid.SessionID) (opened, error) {
	var path string
	if id.IsZero() {
		summary, ok, err := sessions.Latest(r.paths.Sessions, r.cwd)
		if err != nil {
			return opened{}, err
		}
		if !ok {
			// Nothing to resume: fall back to a new session so --resume still
			// launches rather than failing on an empty workspace.
			return r.prepareSession(r.active)
		}
		path = summary.Path
	} else {
		summary, err := sessions.Find(r.paths.Sessions, r.cwd, id)
		if err != nil {
			return opened{}, err
		}
		path = summary.Path
	}
	return r.openStore(path)
}

func (r *Runtime) State() State {
	r.mu.Lock()
	defer r.mu.Unlock()
	return State{Active: r.describeActive(), Phase: r.phase, Problem: r.problem}
}

// Run sends prompt and drives the agent to a final response. inbox carries
// steering the user sends while it runs; it may be nil.
func (r *Runtime) Run(ctx context.Context, prompt string, inbox *agent.Inbox, emit func(agent.Event)) error {
	return r.operate(ctx, func(ctx context.Context, runner *agent.Runner) error {
		return runner.Run(ctx, prompt, inbox, emit)
	})
}

// RunPrompt is Run for a prompt with attachments.
func (r *Runtime) RunPrompt(ctx context.Context, prompt agent.Prompt, inbox *agent.Inbox, emit func(agent.Event)) error {
	return r.operate(ctx, func(ctx context.Context, runner *agent.Runner) error {
		return runner.RunPrompt(ctx, prompt, inbox, emit)
	})
}

// Compact forces a manual compaction of the live session. Like Run it occupies
// the busy phase so it cannot race an active request, and it can be cancelled
// with Esc through the same context.
func (r *Runtime) Compact(ctx context.Context, emit func(agent.Event)) error {
	return r.operate(ctx, func(ctx context.Context, runner *agent.Runner) error {
		return runner.Compact(ctx, emit)
	})
}

// operate runs op on the live runner in the busy phase, outside the lock, so
// every other operation is refused until it returns. Close cancels op's context
// and waits for it.
func (r *Runtime) operate(ctx context.Context, op func(context.Context, *agent.Runner) error) error {
	r.mu.Lock()
	switch r.phase {
	case PhaseClosed:
		r.mu.Unlock()
		return ErrClosed
	case PhaseRunning:
		r.mu.Unlock()
		return ErrBusy
	case PhaseNeedsConfiguration:
		problem := r.problem
		r.mu.Unlock()
		return fmt.Errorf("%w: %v in %s", ErrNotReady, problem, r.paths.ConfigFile)
	case PhaseFollowing:
		r.mu.Unlock()
		return ErrReadOnly
	}
	// Startup leaves catalog metadata to LoadCatalog. A request needs the
	// model's capabilities and compaction its context window, so resolve them
	// before either.
	if err := r.resolveActive(); err != nil {
		r.mu.Unlock()
		return err
	}
	runner := r.runner
	if runner == nil {
		r.mu.Unlock()
		return ErrNotReady
	}
	opCtx, cancel := context.WithCancel(ctx)
	done := make(chan struct{})
	r.phase, r.runCancel, r.runDone = PhaseRunning, cancel, done
	r.mu.Unlock()

	defer func() {
		cancel()
		r.mu.Lock()
		// Close claims the phase before waiting; only a live runtime returns
		// to ready.
		if r.phase == PhaseRunning {
			r.phase = PhaseReady
		}
		r.runCancel, r.runDone = nil, nil
		close(done)
		r.mu.Unlock()
	}()
	return op(opCtx, runner)
}

// Interrupt escalates cancellation of the tool call the agent is currently
// running. attempt is the number of consecutive interrupt presses; the runner
// forwards it to every registered tool. A shell command is interrupted on the
// first press and force-killed on the second if it ignored the interrupt.
func (r *Runtime) Interrupt(attempt int) bool {
	r.mu.Lock()
	runner, running := r.runner, r.phase == PhaseRunning
	r.mu.Unlock()
	return running && runner != nil && runner.Interrupt(attempt)
}

// SwitchModel changes the runner in the current session only after the new
// model has been constructed and its durable model-change entry has synced.
// It also persists the selection by updating default_model in the config file.
func (r *Runtime) SwitchModel(name string) error {
	r.mu.Lock()
	defer r.mu.Unlock()
	if err := r.mutable(); err != nil {
		return err
	}
	if r.phase == PhaseFollowing {
		return ErrReadOnly
	}
	if name == r.active.Name {
		return nil
	}
	profile, ok := r.resolvedSpec(name)
	if !ok {
		return fmt.Errorf("unknown model %q", name)
	}
	if err := profile.Ready(); err != nil {
		return err
	}
	// Effort levels differ between models, so a switch starts on the provider
	// default.
	profile.effort = ""
	runner, err := r.createRunner(profile, r.store)
	if err != nil {
		return err
	}
	// The model_change entry is already durable in the session, so adopt the
	// new runner even if persisting default_model to config.json fails.
	r.active, r.runner, r.problem, r.phase = profile, runner, nil, PhaseReady
	if err := r.saveConfig(func(cfg *config.Config) {
		cfg.DefaultModel = profile.Name
		cfg.ReasoningEffort = ""
	}); err != nil {
		return fmt.Errorf("model switched to %s, but saving config: %w", name, err)
	}
	return nil
}

// Sessions returns the persisted sessions for this workspace, newest first.
// The UI uses it to list candidates for "/resume".
func (r *Runtime) Sessions() ([]sessions.Summary, error) {
	if r.incognito {
		return nil, ErrIncognito
	}
	return sessions.Discover(r.paths.Sessions, r.cwd)
}

// Incognito reports whether this runtime keeps its sessions in memory only.
func (r *Runtime) Incognito() bool { return r.incognito }

// SessionID is the identifier of the live session, or the zero ID when none is
// open. A session that is still empty, or incognito, is excluded: it is
// discarded on close rather than kept as a resume target, so it is never
// reported.
func (r *Runtime) SessionID() typedid.SessionID {
	r.mu.Lock()
	defer r.mu.Unlock()
	if r.view != nil {
		return r.view.ID()
	}
	if r.store == nil || r.store.Empty() || r.incognito {
		return typedid.SessionID{}
	}
	return r.store.ID()
}

// LiveID is the live session's identifier even while it is empty, for a
// frontend that must name a session before its first message. An empty
// session is still discarded on close, so the ID may never be resumable.
func (r *Runtime) LiveID() typedid.SessionID {
	r.mu.Lock()
	defer r.mu.Unlock()
	if r.view != nil {
		return r.view.ID()
	}
	if r.store == nil {
		return typedid.SessionID{}
	}
	return r.store.ID()
}

// SessionHistory returns the live session's active conversation path, in
// conversation order, for read-only replay in the transcript.
func (r *Runtime) SessionHistory() []session.Entry {
	r.mu.Lock()
	defer r.mu.Unlock()
	if r.view != nil {
		return r.view.ActivePath()
	}
	if r.store == nil {
		return nil
	}
	return r.store.ActivePath()
}

// SessionPreview returns the last maxTurns user turns of a persisted session
// for a read-only preview. It reads the tail of the file directly, so it does
// not scan every session in the workspace or parse the whole transcript, and it
// never opens or modifies the file.
func (r *Runtime) SessionPreview(path string, maxTurns int) ([]session.Entry, error) {
	return sessions.TailEntries(path, maxTurns)
}

// DescribeTool resolves the transcript display for a persisted tool call
// through the tool that owns it, so a replayed session shows the same
// presentation the call had live.
func (r *Runtime) DescribeTool(name string, args json.RawMessage, result string, failed bool, details json.RawMessage) codetools.Display {
	return codetools.Describe(name, args, result, failed, details, r.cwd)
}

// ContextUsage reports the current context size in tokens and whether that value
// is known. A resumed session carries the last provider-reported count so the
// status line shows it instead of an unknown placeholder.
func (r *Runtime) ContextUsage() (tokens.Count, bool) {
	r.mu.Lock()
	defer r.mu.Unlock()
	if r.runner == nil {
		return 0, false
	}
	return r.runner.ContextUsage()
}

// Resume replaces the live session with the persisted session named by id. The
// replacement is fully opened and validated before the current session is
// closed, so a failure leaves the current session usable.
func (r *Runtime) Resume(id typedid.SessionID) error {
	r.mu.Lock()
	defer r.mu.Unlock()
	if err := r.mutable(); err != nil {
		return err
	}
	if r.incognito {
		return ErrIncognito
	}
	summary, err := sessions.Find(r.paths.Sessions, r.cwd, id)
	if err != nil {
		return err
	}
	target, err := r.openStore(summary.Path)
	if err != nil {
		return err
	}
	r.swap(target)
	return nil
}

// NewSession prepares the complete replacement before closing the current
// store. A failure therefore leaves the existing session usable.
func (r *Runtime) NewSession() error {
	r.mu.Lock()
	defer r.mu.Unlock()
	if err := r.mutable(); err != nil {
		return err
	}
	target, err := r.prepareSession(r.active)
	if err != nil {
		return err
	}
	r.swap(target)
	return nil
}

// Close cancels any running operation, waits for it, and closes the session.
// It claims the closed phase before waiting, so nothing can start while the
// operation winds down and have its store closed underneath it.
func (r *Runtime) Close() error {
	r.mu.Lock()
	if r.phase == PhaseClosed {
		r.mu.Unlock()
		return nil
	}
	r.phase = PhaseClosed
	cancel, done := r.runCancel, r.runDone
	sideCancel, sideDone := r.sideCancel, r.sideDone
	r.mu.Unlock()
	if sideCancel != nil {
		sideCancel()
	}
	if done != nil {
		cancel()
		<-done
	}
	if sideDone != nil {
		<-sideDone
	}

	r.mu.Lock()
	defer r.mu.Unlock()
	if r.store == nil {
		return r.cleanupErr
	}
	err := errors.Join(r.cleanupErr, r.closeStore(r.store))
	r.store, r.runner = nil, nil
	return err
}

// systemPrompt resolves the user's global AGENTS.md, the context files that
// apply to the working directory when enabled, and the instructions given at
// startup, and builds the durable system prompt for a new session.
func (r *Runtime) systemPrompt() (string, error) {
	var files []contextfiles.File
	global, hasGlobal := contextfiles.Global(r.paths.ConfigDir)
	if hasGlobal {
		files = append(files, global)
	}
	if r.config.ContextFilesEnabled() {
		discovered, err := contextfiles.Load(r.cwd)
		if err != nil {
			return "", err
		}
		// Working inside the config directory would otherwise list the global
		// file twice.
		files = append(files, slices.DeleteFunc(discovered, func(file contextfiles.File) bool {
			return hasGlobal && sameContextFile(file.Path, global.Path)
		})...)
	}
	// An instruction file that was also discovered is listed once, in the
	// place it was given, so the order the caller chose holds.
	files = slices.DeleteFunc(files, func(file contextfiles.File) bool {
		return slices.ContainsFunc(r.instructions, func(given contextfiles.File) bool { return sameContextFile(given.Path, file.Path) })
	})
	// Given files are read afresh, as discovered ones are, so an edit applies
	// to the next new session.
	for _, given := range r.instructions {
		if given.Path != "" {
			fresh, err := contextfiles.Read(given.Path)
			if err != nil {
				return "", fmt.Errorf("instructions: %w", err)
			}
			given = fresh
		}
		files = append(files, given)
	}
	return prompt.System(r.basePrompt, r.cwd, files, r.config.WebSearch.Enabled()), nil
}

// sameContextFile reports whether a and b refer to the same file, including
// across symlinks (for example a dotfiles repo linked into ~/.config).
func sameContextFile(a, b string) bool {
	if a == "" || b == "" {
		return false
	}
	if a == b {
		return true
	}
	ai, err := os.Stat(a)
	if err != nil {
		return false
	}
	bi, err := os.Stat(b)
	return err == nil && os.SameFile(ai, bi)
}

// prepareSession creates a new session for profile. A model that is not ready
// still gets its session, opened with the problem that keeps it from running.
func (r *Runtime) prepareSession(profile modelSpec) (opened, error) {
	store, err := r.createSession()
	if err != nil {
		return opened{}, err
	}
	if problem := profile.Ready(); problem != nil {
		return opened{store: store, profile: profile, problem: problem}, nil
	}
	runner, err := r.createRunner(profile, store)
	if err != nil {
		_ = r.closeStore(store)
		return opened{}, err
	}
	return opened{store: store, runner: runner, profile: profile}, nil
}

// openStore opens a persisted session on the model it last recorded, so a
// resumed conversation continues with the model that was answering it. When
// that model no longer resolves, or the session never recorded one, it
// continues on the current model instead.
//
// A model change is appended only when the model that will answer differs
// from the session's last record, so the log always says which model wrote
// each reply. Restoring the recorded model adds nothing.
//
// A session another kon has open is opened as a view to follow instead.
func (r *Runtime) openStore(path string) (opened, error) {
	store, err := r.openSession(path)
	if errors.Is(err, session.ErrInUse) {
		return r.openView(path)
	}
	if err != nil {
		return opened{}, err
	}
	last := lastModelChange(store.ActivePath())
	profile := r.recordedProfile(last)
	if problem := profile.Ready(); problem != nil {
		return opened{store: store, profile: profile, problem: problem}, nil
	}
	build := r.createRunner
	if last != nil && last.Name == profile.Name && last.ExternalID.String() == profile.ModelID {
		build = r.buildRunner
	}
	runner, err := build(profile, store)
	if err != nil {
		_ = r.closeStore(store)
		return opened{}, err
	}
	return opened{store: store, runner: runner, profile: profile}, nil
}

// recordedProfile is the model a session last recorded, or the current model
// when the session never recorded one, it no longer resolves, or Options
// pinned the model.
func (r *Runtime) recordedProfile(last *session.ModelSelection) modelSpec {
	if last != nil && !r.pinned {
		if recorded, ok := r.configuredSpec(last.Name); ok {
			return recorded
		}
	}
	return r.active
}

// lastModelChange is the newest model selection recorded on a path, or nil.
func lastModelChange(path []session.Entry) *session.ModelSelection {
	for i := len(path) - 1; i >= 0; i-- {
		if path[i].Type == session.EntryTypeModelChange && path[i].Model != nil {
			return path[i].Model
		}
	}
	return nil
}

func (r *Runtime) mutable() error {
	if r.phase == PhaseClosed {
		return ErrClosed
	}
	if r.phase == PhaseRunning {
		return ErrBusy
	}
	return nil
}

func describe(profile modelSpec) Model {
	return Model{
		Name: profile.Name, WireFormat: string(profile.WireFormat()), ExternalID: profile.ModelID,
		ContextWindow:    profile.ContextWindowTokens,
		Inputs:           slices.Clone(profile.Inputs),
		OutputPrice:      profile.Cost.Output,
		ReasoningEfforts: slices.Clone(profile.ReasoningEfforts), ReasoningEffort: profile.effort,
	}
}
