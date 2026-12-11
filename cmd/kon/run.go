package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"io"
	"os"
	"os/signal"
	"path/filepath"
	"strings"
	"syscall"

	"charm.land/lipgloss/v2"
	"github.com/charmbracelet/x/term"

	"kon.kitsu.red/core/session"
	"kon.kitsu.red/core/typedid"
	"kon.kitsu.red/internal/app"
	"kon.kitsu.red/internal/buildinfo"
	"kon.kitsu.red/internal/codetools"
	"kon.kitsu.red/internal/config"
	"kon.kitsu.red/internal/headless"
	"kon.kitsu.red/internal/ui"
)

const runSynopsis = "kon run [flags] [message...]"

func runCommand() command {
	return command{
		name:     "run",
		summary:  "send one prompt without the full-screen UI",
		synopsis: runSynopsis,
		detail: "Send one prompt in the current directory and stream the reply to stdout,\n" +
			"rendered as Markdown when stdout is a terminal.\n" +
			"The message is the arguments after the flags, or piped stdin when there\n" +
			"are none. With --stdin, stdin is appended to the arguments after a blank line.\n" +
			"Tools run without confirmation, as they do in the full-screen UI.\n\n" +
			"  --model <name>         use this model for this run; the config is not changed\n" +
			"  --effort <level>       use this reasoning effort for this run\n" +
			"  --resume, -r           continue the most recent session in this directory\n" +
			"  --resume=<id>          continue a specific session\n" +
			"  --incognito            keep this run's session in memory; it is never saved\n" +
			"  --format text|json     stream text (default), or write one JSON event per line\n" +
			"  --stdin                append stdin to the message\n" +
			"  --system-prompt-override <file>\n" +
			"                         replace kon's built-in instructions in a new session\n" +
			"  --instructions <text>  add instructions as if from an AGENTS.md; repeatable\n" +
			"  --instructions-file <file>\n" +
			"                         add a file as if it were an AGENTS.md; repeatable\n\n" +
			"Exit status is 0 when the turn completes, 1 on error, 2 on a usage error,\n" +
			"and 130 when interrupted.",
		run: runRun,
	}
}

// runArgs is the parsed command line of kon run.
type runArgs struct {
	message       []string
	model, effort string
	resume        bool
	resumeID      typedid.SessionID
	incognito     bool
	format        headless.Format
	// systemPrompt is the file named by --system-prompt-override.
	systemPrompt string
	// instructions are each --instructions and --instructions-file, in order.
	instructions []instruction
	// stdin appends stdin to a message given as arguments. Without it stdin
	// is read only when there is no message, so a caller that leaves stdin
	// open without writing to it cannot stall a run it gave a message.
	stdin bool
}

// parseRunArgs reads flags up to the first word of the message, or "--", so a
// message may contain words that look like flags. It is hand-written for the
// same reason as the root command's: --resume takes an optional value.
func parseRunArgs(args []string) (runArgs, error) {
	parsed := runArgs{format: headless.FormatText}
	value := func(i *int, name string) (string, error) {
		if *i+1 >= len(args) {
			return "", fmt.Errorf("%s needs a value", name)
		}
		*i++
		return args[*i], nil
	}
	for i := 0; i < len(args); i++ {
		arg := args[i]
		name, inline, hasInline := strings.Cut(arg, "=")
		var err error
		switch {
		case arg == "-h" || arg == "--help":
			return runArgs{}, flag.ErrHelp
		case arg == "--":
			parsed.message = args[i+1:]
			return parsed, parsed.check()
		case !strings.HasPrefix(arg, "-"):
			parsed.message = args[i:]
			return parsed, parsed.check()
		case arg == "--resume" || arg == "-r":
			parsed.resume = true
			if i+1 < len(args) && strings.HasPrefix(args[i+1], "ses_") {
				i++
				parsed.resumeID, err = typedid.ParseSessionID(args[i])
			}
		case arg == "--stdin":
			parsed.stdin = true
		case arg == "--incognito":
			parsed.incognito = true
		case name == "--resume" && hasInline:
			parsed.resume = true
			parsed.resumeID, err = typedid.ParseSessionID(inline)
		case name == "--model" || name == "--effort" || name == "--format" || name == "--system-prompt-override" || name == "--instructions" || name == "--instructions-file":
			v := inline
			if !hasInline {
				v, err = value(&i, name)
			}
			switch name {
			case "--model":
				parsed.model = v
			case "--effort":
				parsed.effort = v
			case "--system-prompt-override":
				// An empty value would otherwise mean no override at all.
				if v == "" && err == nil {
					err = errors.New("--system-prompt-override needs a file")
				}
				parsed.systemPrompt = v
			case "--instructions", "--instructions-file":
				parsed.instructions = append(parsed.instructions, instruction{value: v, file: name == "--instructions-file"})
			default:
				parsed.format = headless.Format(v)
			}
		default:
			return runArgs{}, fmt.Errorf("unknown flag %q", arg)
		}
		if err != nil {
			return runArgs{}, err
		}
	}
	return parsed, parsed.check()
}

func (a runArgs) check() error {
	// Continuing a saved session would write to it, which incognito promises
	// not to do.
	if a.incognito && a.resume {
		return errors.New("--incognito cannot be combined with --resume")
	}
	if a.format != headless.FormatText && a.format != headless.FormatJSON {
		return fmt.Errorf("--format must be text or json, not %q", a.format)
	}
	return nil
}

// prompt joins the message words. Stdin is the message when there are no
// words and it is piped, and is appended after them with --stdin, so
// `git diff | kon run --stdin review this` sends the instruction and then the
// diff.
func (a runArgs) prompt(stdin io.Reader, piped bool) (string, error) {
	prompt := strings.Join(a.message, " ")
	if a.stdin || (len(a.message) == 0 && piped) {
		b, err := io.ReadAll(stdin)
		if err != nil {
			return "", fmt.Errorf("read stdin: %w", err)
		}
		if input := strings.TrimRight(string(b), "\n"); strings.TrimSpace(input) != "" {
			if prompt != "" {
				prompt += "\n\n"
			}
			prompt += input
		}
	}
	if strings.TrimSpace(prompt) == "" {
		return "", errors.New("no message: pass it as arguments or on stdin")
	}
	return prompt, nil
}

// maxSubagentDepth is how deep kon run may nest beneath a person's own kon: a
// subagent may delegate once more, and no further, so an agent that keeps
// delegating cannot fork without bound.
const maxSubagentDepth = 2

func runRun(args []string) error {
	parsed, err := parseRunArgs(args)
	if err != nil {
		return usageError(err)
	}
	if depth := codetools.Depth(); depth > maxSubagentDepth {
		return fmt.Errorf("subagents nested %d deep, past limit of %d; do task directly", depth, maxSubagentDepth)
	}
	prompt, err := parsed.prompt(os.Stdin, !isTerminal(os.Stdin))
	if err != nil {
		return usageError(err)
	}
	var systemPrompt string
	if parsed.systemPrompt != "" {
		if systemPrompt, err = readSystemPrompt(parsed.systemPrompt); err != nil {
			return err
		}
	}
	instructions, err := readInstructions(parsed.instructions)
	if err != nil {
		return err
	}
	paths, err := config.ResolvePaths()
	if err != nil {
		return err
	}
	return withStorage(paths, func() error {
		cfg, err := config.Initialize(paths)
		if err != nil {
			return err
		}
		cwd, err := workingDirectory()
		if err != nil {
			return err
		}
		runtime, err := app.Start(cfg, paths, cwd, buildinfo.Version(), app.Options{
			Resume: parsed.resume, SessionID: parsed.resumeID, Model: parsed.model, Effort: parsed.effort,
			// A subagent of an incognito session is incognito too.
			Parent: parentSession(), Incognito: parsed.incognito || codetools.Incognito(),
			SystemPrompt: systemPrompt, Instructions: instructions,
		})
		if err != nil {
			return err
		}
		out := headless.Output{Format: parsed.format, Stdout: os.Stdout, CWD: cwd, Started: recordJobSession}
		// Progress is for a person watching; a log or a pipe gets only the
		// conversation.
		if parsed.format == headless.FormatText && isTerminal(os.Stderr) {
			out.Progress = os.Stderr
		}
		// A person reading the reply sees it rendered, as kon md would show
		// it; a pipe or file gets the Markdown source.
		if parsed.format == headless.FormatText && isTerminal(os.Stdout) {
			out.Stdout = lipgloss.Writer
			width := terminalWidth(os.Stdout)
			out.Render = func(w io.Writer) io.WriteCloser { return ui.NewMarkdownPrinter(w, width) }
		}
		ctx, stop := interruptible(runtime)
		defer stop()
		runErr := headless.Run(ctx, runtime, prompt, out)
		if runErr == nil {
			recordJobAnswer(runtime.SessionHistory())
		}
		closeErr := runtime.Close()
		if ctx.Err() != nil {
			return errors.Join(&exitError{code: 130}, closeErr)
		}
		return errors.Join(runErr, closeErr)
	})
}

// parentSession is the session of the agent whose shell started this run, if
// any; the shell tool exports it as KON_SESSION.
func parentSession() typedid.SessionID {
	id, err := typedid.ParseSessionID(os.Getenv("KON_SESSION"))
	if err != nil {
		return typedid.SessionID{}
	}
	return id
}

// recordJobSession writes this run's session into the directory of the
// background job running it, which KON_JOB names, so the parent's job list
// can show the subagent's conversation. Outside a job it does nothing.
func recordJobSession(id typedid.SessionID) {
	dir := os.Getenv("KON_JOB")
	if dir == "" || id.IsZero() {
		return
	}
	_ = os.WriteFile(filepath.Join(dir, "session"), []byte(id.String()+"\n"), 0o600)
}

// recordJobAnswer writes this run's final assistant message into the
// directory of the background job running it, so the parent's exit notice can
// quote the answer whole rather than the tail of the full turn log. Outside a
// job it does nothing.
func recordJobAnswer(history []session.Entry) {
	dir := os.Getenv("KON_JOB")
	if dir == "" {
		return
	}
	for i := len(history) - 1; i >= 0; i-- {
		if message := history[i].Message; message != nil && message.Role == session.RoleAssistant && message.Text() != "" {
			_ = os.WriteFile(filepath.Join(dir, "answer"), []byte(message.Text()), 0o600)
			return
		}
	}
}

// interruptible cancels the run on the first interrupt or terminate signal,
// as the first Esc does in the full-screen UI, which stops a running command
// cleanly. A later interrupt escalates to killing a command that ignored it.
func interruptible(runtime *app.Runtime) (context.Context, func()) {
	ctx, cancel := context.WithCancel(context.Background())
	signals := make(chan os.Signal, 1)
	signal.Notify(signals, os.Interrupt, syscall.SIGTERM)
	done := make(chan struct{})
	go func() {
		presses := 0
		for {
			select {
			case <-signals:
				presses++
				cancel()
				if presses > 1 {
					runtime.Interrupt(presses)
				}
			case <-done:
				return
			}
		}
	}()
	return ctx, func() {
		signal.Stop(signals)
		close(done)
		cancel()
	}
}

// terminalWidth is the column count of the terminal f, or 80 when it cannot
// be read.
func terminalWidth(f *os.File) int {
	width, _, err := term.GetSize(f.Fd())
	if err != nil || width < 1 {
		return 80
	}
	return width
}

// isTerminal reports whether f is a terminal. Being a character device is not
// enough: /dev/null is one too, and output sent there must not be rendered
// for a reader who is not there.
func isTerminal(f *os.File) bool {
	return term.IsTerminal(f.Fd())
}
