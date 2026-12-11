package app

import (
	"context"
	"encoding/json"
	"errors"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"sync/atomic"
	"testing"

	"kon.kitsu.red/core/agent"
	"kon.kitsu.red/core/provider"
	"kon.kitsu.red/core/session"
	"kon.kitsu.red/core/tokens"
	"kon.kitsu.red/core/tool"
	"kon.kitsu.red/core/typedid"
	"kon.kitsu.red/internal/codetools"
	"kon.kitsu.red/internal/config"
	"kon.kitsu.red/internal/contextfiles"
	"kon.kitsu.red/internal/sessions"
)

type blockingProvider struct{ started chan struct{} }

func (p *blockingProvider) Stream(ctx context.Context, _ []session.Message, _ []session.ToolDefinition, _ func(provider.Event)) (session.Message, error) {
	close(p.started)
	<-ctx.Done()
	return session.Message{}, ctx.Err()
}

func (*blockingProvider) Complete(context.Context, []session.Message, []session.ToolDefinition, tokens.Count, func(provider.Event)) (session.Message, error) {
	return session.Message{}, errors.New("unexpected completion")
}

// windingProvider blocks a request until cancelled, then keeps winding down
// until released, which holds open the window where Close waits for the run.
type windingProvider struct{ started, cancelled, release chan struct{} }

func (p *windingProvider) Stream(ctx context.Context, _ []session.Message, _ []session.ToolDefinition, _ func(provider.Event)) (session.Message, error) {
	close(p.started)
	<-ctx.Done()
	close(p.cancelled)
	<-p.release
	return session.Message{}, ctx.Err()
}

func (*windingProvider) Complete(context.Context, []session.Message, []session.ToolDefinition, tokens.Count, func(provider.Event)) (session.Message, error) {
	return session.Message{}, errors.New("unexpected completion")
}

func TestNewSessionFailureKeepsCurrentSession(t *testing.T) {
	store := testStore(t)
	runner := new(agent.Runner)
	runtime := &Runtime{
		active: modelSpec{Model: config.Model{Name: "default", Type: "openai", ModelID: "model"}},
		store:  store, runner: runner,
		createSession: func() (*session.Store, error) { return nil, errors.New("disk full") },
	}
	if err := runtime.NewSession(); err == nil {
		t.Fatal("expected replacement failure")
	}
	if runtime.store != store || runtime.runner != runner {
		t.Fatal("live session changed after replacement failure")
	}
	if _, err := store.AppendMessage(session.Message{Role: session.RoleUser, Parts: []session.Part{{Type: session.PartText, Text: "still usable"}}}); err != nil {
		t.Fatalf("old session is unusable: %v", err)
	}
}

func TestNewSessionSwapsThenClosesPreviousStore(t *testing.T) {
	previous := testStore(t)
	replacement := testStore(t)
	runtime := &Runtime{
		active: modelSpec{Model: config.Model{Name: "default", Type: "openai", ModelID: "model"}},
		store:  previous, runner: new(agent.Runner),
		createSession: func() (*session.Store, error) { return replacement, nil },
		createRunner:  func(modelSpec, *session.Store) (*agent.Runner, error) { return new(agent.Runner), nil },
	}
	if err := runtime.NewSession(); err != nil {
		t.Fatal(err)
	}
	if runtime.store != replacement {
		t.Fatal("replacement store was not installed")
	}
	if _, err := previous.AppendMessage(session.Message{Role: session.RoleUser, Parts: []session.Part{{Type: session.PartText, Text: "closed"}}}); err == nil {
		t.Fatal("previous store remained open")
	}
}

// configured returns the default config with one runnable explicit profile.
func configured(modelID string) config.Config {
	cfg := config.Default()
	cfg.DefaultModel = "default"
	cfg.Models = []config.Model{{Name: "default", Type: "openai-compatible", ModelID: modelID, BaseURL: "https://api.openai.com/v1"}}
	return cfg
}

func TestUnconfiguredDefaultIsExplicitState(t *testing.T) {
	cfg := config.Default()
	paths := config.Paths{Sessions: t.TempDir(), ConfigFile: t.TempDir() + "/config.json"}
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	state := runtime.State()
	if state.Ready() || state.Phase != PhaseNeedsConfiguration || state.Problem == nil || state.Active.Name != "" {
		t.Fatalf("unexpected state: %#v", state)
	}
}

func TestLoginAddsDerivedModelWithoutMaterializingIt(t *testing.T) {
	server := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if r.Header.Get("Authorization") != "Bearer secret" {
			w.WriteHeader(http.StatusUnauthorized)
			return
		}
		w.Write([]byte(`{"data":[{"id":"private/model"}]}`))
	}))
	defer server.Close()
	root := t.TempDir()
	paths := config.Paths{
		ConfigFile:     filepath.Join(root, "config.json"),
		Sessions:       filepath.Join(root, "sessions"),
		ProviderModels: filepath.Join(root, "provider-models.json"),
	}
	if err := config.Default().Save(paths.ConfigFile); err != nil {
		t.Fatal(err)
	}
	runtime, err := New(config.Default(), paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	count, verified, err := runtime.Login(context.Background(), config.Provider{ID: "openai", Type: "openai", BaseURL: server.URL, APIKey: "secret"})
	if err != nil || !verified || count != 1 {
		t.Fatalf("login: count=%d verified=%v error=%v", count, verified, err)
	}
	const derived = "openai/private/model"
	found := false
	for _, model := range runtime.Models() {
		if model.Name == derived {
			if model.Source != "provider list" {
				t.Fatalf("source = %q", model.Source)
			}
			found = true
		}
	}
	if !found {
		t.Fatal("discovered model missing from picker")
	}
	if err := runtime.SwitchModel(derived); err != nil {
		t.Fatal(err)
	}
	// Starting from the empty default, login plus a switch is a full setup.
	if state := runtime.State(); !state.Ready() {
		t.Fatalf("state after switch = %#v", state)
	}
	saved, err := config.Load(paths.ConfigFile)
	if err != nil {
		t.Fatal(err)
	}
	if saved.DefaultModel != derived || len(saved.Models) != 0 {
		t.Fatalf("derived selection was materialized: %#v", saved)
	}
	if len(loadProviderModels(paths.ProviderModels)["openai"]) != 1 {
		t.Fatal("provider discovery was not cached")
	}
	reopened, err := New(saved, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer reopened.Close()
	found = false
	for _, model := range reopened.Models() {
		if model.Name == derived {
			found = true
		}
	}
	if !found {
		t.Fatal("derived model was not available offline after restart")
	}
}

func TestLoginProvidersComeFromCatalog(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	runtime, err := New(config.Default(), paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	if runtime.catalog.Load() != nil {
		t.Fatal("catalog loaded at startup")
	}
	ids := runtime.LoginProviders()
	for _, id := range []string{"fireworks-ai", "deepinfra", "ai21", "openai", "ollama"} {
		if !slices.Contains(ids, id) {
			t.Fatalf("%q missing from login options", id)
		}
	}
	entry, ok := runtime.LoginEntry("fireworks-ai")
	if !ok || entry.Connection.BaseURL != "https://api.fireworks.ai/inference/v1" {
		t.Fatalf("catalog login entry = %#v, %v", entry, ok)
	}
	if _, ok := runtime.LoginEntry("does-not-exist"); ok {
		t.Fatal("unknown catalog provider was accepted")
	}
}

func TestCatalogModelUsesDisplayNameWithConnectionID(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cfg := config.Default()
	cfg.Providers = []config.Provider{{ID: "fireworks-2", CatalogProvider: "fireworks-ai", Type: "openai-compatible", BaseURL: "https://api.fireworks.ai/inference/v1"}}
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	const name = "fireworks-2/accounts/fireworks/models/deepseek-v4-pro"
	for _, model := range runtime.Models() {
		if model.Name == name {
			if model.ConnectionID != "fireworks-2" || model.DisplayName != "DeepSeek V4 Pro" || model.ExternalID != "accounts/fireworks/models/deepseek-v4-pro" {
				t.Fatalf("model = %#v", model)
			}
			return
		}
	}
	t.Fatalf("%s missing from model list", name)
}

func TestDerivedModelChangeRecordsConnectionAndWireFormat(t *testing.T) {
	cfg := config.Default()
	cfg.Providers = []config.Provider{{ID: "fireworks-2", Type: "openai-compatible", BaseURL: "https://example.test/v1"}}
	cfg.DefaultModel = "fireworks-2/deepseek-v4"
	root := t.TempDir()
	runtime, err := New(cfg, config.Paths{Sessions: filepath.Join(root, "sessions"), ConfigFile: filepath.Join(root, "config.json")}, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	for _, entry := range runtime.SessionHistory() {
		if entry.Model == nil {
			continue
		}
		if entry.Model.Name != cfg.DefaultModel || entry.Model.WireFormat != "openai-compatible" || entry.Model.ConnectionID != "fireworks-2" || entry.Model.ExternalID.String() != "deepseek-v4" {
			t.Fatalf("model selection = %#v", entry.Model)
		}
		return
	}
	t.Fatal("initial model selection was not recorded")
}

func TestExplicitModelChangeOmitsConnectionID(t *testing.T) {
	cfg := configured("gpt-4o")
	root := t.TempDir()
	runtime, err := New(cfg, config.Paths{Sessions: filepath.Join(root, "sessions"), ConfigFile: filepath.Join(root, "config.json")}, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	for _, entry := range runtime.SessionHistory() {
		if entry.Model != nil {
			if entry.Model.WireFormat != "openai-compatible" || entry.Model.ConnectionID != "" {
				t.Fatalf("explicit model selection = %#v", entry.Model)
			}
			return
		}
	}
	t.Fatal("initial model selection was not recorded")
}

func TestCycleEffortSavesAndSwitchResetsIt(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cfg := configured("gpt")
	cfg.Models[0].ReasoningEfforts = []string{"low", "high"}
	cfg.Models = append(cfg.Models, config.Model{Name: "other", ModelID: "gpt-2", BaseURL: "https://example.test/v1", ReasoningEfforts: []string{"low"}})
	cfg.ReasoningEffort = "high"
	if err := cfg.Save(paths.ConfigFile); err != nil {
		t.Fatal(err)
	}
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	if got := runtime.State().Active.ReasoningEffort; got != "high" {
		t.Fatalf("saved effort = %q", got)
	}
	var got []string
	for range 2 {
		effort, err := runtime.CycleEffort()
		if err != nil {
			t.Fatal(err)
		}
		got = append(got, effort)
	}
	if !slices.Equal(got, []string{"", "low"}) {
		t.Fatalf("cycle = %q", got)
	}
	if saved, err := config.Load(paths.ConfigFile); err != nil || saved.ReasoningEffort != "low" {
		t.Fatalf("saved effort = %q, %v", saved.ReasoningEffort, err)
	}
	if err := runtime.NewSession(); err != nil || runtime.State().Active.ReasoningEffort != "low" {
		t.Fatalf("new session effort = %q, %v", runtime.State().Active.ReasoningEffort, err)
	}
	if err := runtime.SwitchModel("other"); err != nil {
		t.Fatal(err)
	}
	if got := runtime.State().Active.ReasoningEffort; got != "" {
		t.Fatalf("effort after switch = %q", got)
	}
	if saved, err := config.Load(paths.ConfigFile); err != nil || saved.ReasoningEffort != "" {
		t.Fatalf("saved effort after switch = %q, %v", saved.ReasoningEffort, err)
	}
}

func TestSetEffortSavesALevelAndRefusesOthers(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cfg := configured("gpt")
	cfg.Models[0].ReasoningEfforts = []string{"low", "high"}
	if err := cfg.Save(paths.ConfigFile); err != nil {
		t.Fatal(err)
	}
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	if err := runtime.SetEffort("high"); err != nil {
		t.Fatal(err)
	}
	if got := runtime.State().Active.ReasoningEffort; got != "high" {
		t.Fatalf("effort = %q", got)
	}
	if saved, err := config.Load(paths.ConfigFile); err != nil || saved.ReasoningEffort != "high" {
		t.Fatalf("saved effort = %q, %v", saved.ReasoningEffort, err)
	}
	if err := runtime.SetEffort("max"); err == nil || runtime.State().Active.ReasoningEffort != "high" {
		t.Fatalf("unlisted effort: err = %v, effort = %q", err, runtime.State().Active.ReasoningEffort)
	}
	if err := runtime.SetEffort(""); err != nil || runtime.State().Active.ReasoningEffort != "" {
		t.Fatalf("default effort: err = %v, effort = %q", err, runtime.State().Active.ReasoningEffort)
	}
}

func TestLiveIDNamesAnEmptySession(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	runtime, err := New(configured("gpt"), paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	if !runtime.SessionID().IsZero() {
		t.Fatal("an empty session has a resumable ID")
	}
	if runtime.LiveID().IsZero() {
		t.Fatal("an empty session has no live ID")
	}
}

func TestUnlistedSavedEffortFallsBackToDefault(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cfg := configured("gpt")
	cfg.Models[0].ReasoningEfforts = []string{"low", "high"}
	cfg.ReasoningEffort = "max"
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	if state := runtime.State(); !state.Ready() || state.Active.ReasoningEffort != "" {
		t.Fatalf("state = %#v", state)
	}
}

func TestToggleOnlyCatalogModelCanTurnReasoningOff(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cfg := config.Default()
	cfg.Providers = []config.Provider{{ID: "fireworks-ai", Type: "openai-compatible", BaseURL: "https://api.fireworks.ai/inference/v1"}}
	cfg.DefaultModel = "fireworks-ai/accounts/fireworks/models/kimi-k2p6"
	cfg.ReasoningEffort = "none"
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	// The saved effort waits for the catalog to confirm the model accepts it.
	if active := runtime.State().Active; active.ReasoningEffort != "" {
		t.Fatalf("effort before catalog = %q", active.ReasoningEffort)
	}
	runtime.LoadCatalog()
	if active := runtime.State().Active; !slices.Equal(active.ReasoningEfforts, []string{"none"}) || active.ReasoningEffort != "none" {
		t.Fatalf("active after catalog = %#v", active)
	}
	if effort, err := runtime.CycleEffort(); err != nil || effort != "" {
		t.Fatalf("effort = %q, %v", effort, err)
	}
}

// TestDerivedModelIsPricedFromCatalog checks that a derived model takes its
// prices from the catalog, while an explicit profile keeps only what its
// config says, even for a model the catalog knows.
func TestDerivedModelIsPricedFromCatalog(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cfg := config.Default()
	cfg.Providers = []config.Provider{{ID: "anthropic", Type: "anthropic"}}
	cfg.Models = []config.Model{{Name: "mine", Type: "anthropic", ModelID: "claude-sonnet-4-5"}}
	cfg.DefaultModel = "mine"
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	metadata, ok := runtime.catalogService().Model("anthropic", "claude-sonnet-4-5")
	if !ok || metadata.Cost.Input == 0 {
		t.Fatalf("catalog has no price for the model: %+v", metadata)
	}
	derived, _ := runtime.resolveModel("anthropic/claude-sonnet-4-5")
	if derived.Cost != config.Cost(metadata.Cost) {
		t.Fatalf("derived cost = %+v, want the catalog's %+v", derived.Cost, metadata.Cost)
	}
	if explicit, _ := runtime.resolveModel("mine"); explicit.Cost != (config.Cost{}) {
		t.Fatalf("explicit profile took catalog prices: %+v", explicit.Cost)
	}
}

func TestSubagentUsageReadsChildSessions(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cwd := t.TempDir()
	for _, incognito := range []bool{false, true} {
		runtime, err := Start(config.Default(), paths, cwd, "test", Options{Incognito: incognito})
		if err != nil {
			t.Fatal(err)
		}
		child, err := sessions.New(paths.Sessions, cwd, "test", "system", runtime.store.ID())
		if err != nil {
			t.Fatal(err)
		}
		answer := session.TextMessage(session.RoleAssistant, "done")
		answer.Usage = &session.Usage{PromptTokens: 10, CompletionTokens: 2, Cost: 0.5}
		for _, message := range []session.Message{session.TextMessage(session.RoleUser, "task"), answer} {
			if _, err := child.AppendMessage(message); err != nil {
				t.Fatal(err)
			}
		}
		want := 0.5
		if incognito {
			// Its real subagents would be incognito and write nothing.
			want = 0
		}
		if got := runtime.SubagentUsage().Cost; got != want {
			t.Fatalf("incognito=%v: subagent cost = %v, want %v", incognito, got, want)
		}
		child.Close()
		runtime.Close()
	}
}

// A derived model's output limit sizes its compaction summary, so it comes
// from the catalog; an explicit profile states its own.
func TestDerivedModelTakesItsOutputLimitFromCatalog(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cfg := config.Default()
	cfg.Providers = []config.Provider{{ID: "anthropic", Type: "anthropic"}}
	cfg.Models = []config.Model{{Name: "mine", Type: "anthropic", ModelID: "claude-sonnet-4-5"}}
	cfg.DefaultModel = "mine"
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	metadata, ok := runtime.catalogService().Model("anthropic", "claude-sonnet-4-5")
	if !ok || metadata.Limit.Output == 0 {
		t.Fatalf("catalog has no output limit for the model: %+v", metadata)
	}
	if derived, _ := runtime.resolveModel("anthropic/claude-sonnet-4-5"); derived.MaxOutputTokens != tokens.Count(metadata.Limit.Output) {
		t.Fatalf("derived output limit = %d, want the catalog's %d", derived.MaxOutputTokens, metadata.Limit.Output)
	}
	if explicit, _ := runtime.resolveModel("mine"); explicit.MaxOutputTokens != 0 {
		t.Fatalf("explicit profile took the catalog's output limit: %d", explicit.MaxOutputTokens)
	}
}

func TestCycleEffortReadsDerivedModelLevelsFromCatalog(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cfg := config.Default()
	cfg.Providers = []config.Provider{{ID: "fireworks-ai", Type: "openai-compatible", BaseURL: "https://api.fireworks.ai/inference/v1"}}
	cfg.DefaultModel = "fireworks-ai/accounts/fireworks/models/deepseek-v4p1-flash"
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	effort, err := runtime.CycleEffort()
	if err != nil || effort != "low" {
		t.Fatalf("first effort = %q, %v", effort, err)
	}
	if active := runtime.State().Active; active.DisplayName != "DeepSeek V4.1 Flash" || active.ReasoningEffort != "low" {
		t.Fatalf("active = %#v", active)
	}
}

func TestCycleEffortWithoutLevelsReportsIt(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cfg := configured("gpt")
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	if _, err := runtime.CycleEffort(); !errors.Is(err, ErrNoEffort) {
		t.Fatalf("err = %v", err)
	}
}

func TestLoadCatalogPopulatesActiveDerivedModel(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	cfg := config.Default()
	cfg.Providers = []config.Provider{{ID: "fireworks-2", CatalogProvider: "fireworks-ai", Type: "openai-compatible", BaseURL: "https://api.fireworks.ai/inference/v1"}}
	cfg.DefaultModel = "fireworks-2/accounts/fireworks/models/deepseek-v4-pro"
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	before := runtime.State().Active
	if runtime.catalog.Load() != nil {
		t.Fatal("State loaded the catalog")
	}
	if before.ContextWindow != 0 || before.DisplayName != "accounts/fireworks/models/deepseek-v4-pro" || before.ConnectionID != "fireworks-2" {
		t.Fatalf("before catalog = %#v", before)
	}
	runtime.LoadCatalog()
	after := runtime.State().Active
	if after.ContextWindow <= 0 || after.DisplayName != "DeepSeek V4 Pro" || after.Name != cfg.DefaultModel {
		t.Fatalf("after catalog = %#v", after)
	}
	if !runtime.State().Ready() {
		t.Fatal("runtime is not ready after catalog load")
	}
}

func TestFailedLoginDoesNotSaveProvider(t *testing.T) {
	server := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		w.WriteHeader(http.StatusUnauthorized)
	}))
	defer server.Close()
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	if err := config.Default().Save(paths.ConfigFile); err != nil {
		t.Fatal(err)
	}
	runtime, err := New(config.Default(), paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	if _, _, err := runtime.Login(context.Background(), config.Provider{ID: "openai", Type: "openai", BaseURL: server.URL, APIKey: "bad"}); err == nil {
		t.Fatal("invalid key accepted")
	}
	saved, err := config.Load(paths.ConfigFile)
	if err != nil {
		t.Fatal(err)
	}
	if len(saved.Providers) != 0 {
		t.Fatalf("failed login changed config: %#v", saved.Providers)
	}
}

func TestConfiguredProviderDoesNotTriggerStartupNetwork(t *testing.T) {
	var requests atomic.Int32
	server := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		requests.Add(1)
		w.Write([]byte(`{"data":[]}`))
	}))
	defer server.Close()
	cfg := config.Default()
	cfg.Providers = []config.Provider{{ID: "openai", Type: "openai", BaseURL: server.URL, APIKey: "secret"}}
	cfg.DefaultModel = "openai/private/model"
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions")}
	runtime, err := New(cfg, paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	_ = runtime.Models()
	if got := requests.Load(); got != 0 {
		t.Fatalf("startup or model listing made %d provider requests", got)
	}
}

func TestNewPersistsDiscoveredContextFiles(t *testing.T) {
	workspace := t.TempDir()
	if err := os.WriteFile(filepath.Join(workspace, "AGENTS.md"), []byte("workspace rules"), 0o644); err != nil {
		t.Fatal(err)
	}
	sub := filepath.Join(workspace, "service")
	if err := os.MkdirAll(sub, 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(sub, "AGENTS.md"), []byte("service rules"), 0o644); err != nil {
		t.Fatal(err)
	}

	paths := config.Paths{Sessions: t.TempDir(), ConfigFile: filepath.Join(t.TempDir(), "config.json")}
	runtime, err := New(config.Default(), paths, sub, "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()

	entries := runtime.SessionHistory()
	if len(entries) == 0 || entries[0].Message == nil || entries[0].Message.Role != session.RoleSystem {
		t.Fatalf("session has no system prompt: %#v", entries)
	}
	prompt := entries[0].Message.Text()
	if !strings.Contains(prompt, "workspace rules") || !strings.Contains(prompt, "service rules") {
		t.Fatalf("context files missing from persisted prompt:\n%s", prompt)
	}
	if strings.Index(prompt, "workspace rules") > strings.Index(prompt, "service rules") {
		t.Fatalf("context files not ordered outermost first:\n%s", prompt)
	}
}

func TestNewSkipsContextFilesWhenDisabled(t *testing.T) {
	workspace := t.TempDir()
	if err := os.WriteFile(filepath.Join(workspace, "AGENTS.md"), []byte("workspace rules"), 0o644); err != nil {
		t.Fatal(err)
	}
	disabled := false
	cfg := config.Default()
	cfg.ContextFiles = &disabled

	paths := config.Paths{Sessions: t.TempDir(), ConfigFile: filepath.Join(t.TempDir(), "config.json")}
	runtime, err := New(cfg, paths, workspace, "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()

	entries := runtime.SessionHistory()
	if len(entries) == 0 || entries[0].Message == nil {
		t.Fatalf("session has no system prompt: %#v", entries)
	}
	if strings.Contains(entries[0].Message.Text(), "workspace rules") {
		t.Fatalf("disabled context files were still loaded:\n%s", entries[0].Message.Text())
	}
}

func TestNewLoadsGlobalAgentsFileFirst(t *testing.T) {
	configDir, workspace := t.TempDir(), t.TempDir()
	if err := os.WriteFile(filepath.Join(configDir, "AGENTS.md"), []byte("global rules"), 0o644); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(workspace, "AGENTS.md"), []byte("workspace rules"), 0o644); err != nil {
		t.Fatal(err)
	}
	paths := config.Paths{ConfigDir: configDir, Sessions: t.TempDir(), ConfigFile: filepath.Join(configDir, "config.json")}
	prompt := func(cfg config.Config, cwd string) string {
		t.Helper()
		runtime, err := New(cfg, paths, cwd, "test")
		if err != nil {
			t.Fatal(err)
		}
		defer runtime.Close()
		return runtime.SessionHistory()[0].Message.Text()
	}

	got := prompt(config.Default(), workspace)
	global, project := strings.Index(got, "global rules"), strings.Index(got, "workspace rules")
	if global < 0 || project < 0 || global > project {
		t.Fatalf("global file should precede project files:\n%s", got)
	}
	if got := prompt(config.Default(), configDir); strings.Count(got, "global rules") != 1 {
		t.Fatalf("global file repeated when working in the config directory:\n%s", got)
	}
	disabled := false
	cfg := config.Default()
	cfg.ContextFiles = &disabled
	if got := prompt(cfg, workspace); !strings.Contains(got, "global rules") || strings.Contains(got, "workspace rules") {
		t.Fatalf("disabling discovery should keep only the global file:\n%s", got)
	}
}

func TestStartAddsGivenInstructionsLast(t *testing.T) {
	workspace := t.TempDir()
	agents := filepath.Join(workspace, "AGENTS.md")
	if err := os.WriteFile(agents, []byte("workspace rules"), 0o644); err != nil {
		t.Fatal(err)
	}
	paths := config.Paths{Sessions: t.TempDir(), ConfigFile: filepath.Join(t.TempDir(), "config.json")}
	prompt := func(cfg config.Config, given ...contextfiles.File) string {
		t.Helper()
		runtime, err := Start(cfg, paths, workspace, "test", Options{Instructions: given})
		if err != nil {
			t.Fatal(err)
		}
		defer runtime.Close()
		return runtime.SessionHistory()[0].Message.Text()
	}

	review := filepath.Join(t.TempDir(), "review.md")
	if err := os.WriteFile(review, []byte("stale review rules"), 0o644); err != nil {
		t.Fatal(err)
	}
	extra := contextfiles.File{Path: review, Content: "stale review rules"}
	// The file is read again for the session, so an edit since launch shows.
	if err := os.WriteFile(review, []byte("review rules"), 0o644); err != nil {
		t.Fatal(err)
	}
	wantReview := review
	if resolved, err := filepath.EvalSymlinks(review); err == nil {
		wantReview = resolved
	}
	got := prompt(config.Default(), extra)
	if strings.Contains(got, "stale") {
		t.Fatalf("given file not read afresh:\n%s", got)
	}
	project, given := strings.Index(got, "workspace rules"), strings.Index(got, `<instructions path="`+wantReview+`">`)
	if project < 0 || given < 0 || project > given {
		t.Fatalf("given instructions should follow discovered files:\n%s", got)
	}
	// Naming a discovered file moves it to the place it was given.
	got = prompt(config.Default(), contextfiles.File{Path: agents, Content: "workspace rules"}, extra)
	if strings.Count(got, "workspace rules") != 1 || strings.Index(got, "workspace rules") > strings.Index(got, "review rules") {
		t.Fatalf("discovered file not listed once in the given order:\n%s", got)
	}
	disabled := false
	cfg := config.Default()
	cfg.ContextFiles = &disabled
	if got := prompt(cfg, extra); !strings.Contains(got, "review rules") || strings.Contains(got, "workspace rules") {
		t.Fatalf("given instructions should load with discovery off:\n%s", got)
	}
}

func TestStartReplacesBasePromptOnlyForNewSessions(t *testing.T) {
	workspace := t.TempDir()
	paths := config.Paths{Sessions: t.TempDir(), ConfigFile: filepath.Join(t.TempDir(), "config.json")}
	open := func(opts Options) string {
		t.Helper()
		runtime, err := Start(config.Default(), paths, workspace, "test", opts)
		if err != nil {
			t.Fatal(err)
		}
		defer runtime.Close()
		return runtime.SessionHistory()[0].Message.Text()
	}
	got := open(Options{SystemPrompt: "custom rules", Instructions: []contextfiles.File{{Content: "be terse"}}})
	if !strings.HasPrefix(got, "custom rules\n") || !strings.Contains(got, "<instructions>\nbe terse\n</instructions>") {
		t.Fatalf("new session did not use the override:\n%s", got)
	}
	// A resumed session keeps the prompt it was created with.
	saved, err := sessions.New(paths.Sessions, workspace, "test", "saved prompt", typedid.SessionID{})
	if err != nil {
		t.Fatal(err)
	}
	if _, err := saved.AppendMessage(session.TextMessage(session.RoleUser, "hi")); err != nil {
		t.Fatal(err)
	}
	saved.Close()
	if resumed := open(Options{Resume: true, SystemPrompt: "other rules"}); resumed != "saved prompt" {
		t.Fatalf("resumed session prompt changed:\n%s", resumed)
	}
}

func TestCloseCancelsAndWaitsForActiveRun(t *testing.T) {
	store := testStore(t)
	profile := modelSpec{Model: config.Model{Name: "default", Type: "openai", ModelID: "model"}}
	provider := &blockingProvider{started: make(chan struct{})}
	runtime := &Runtime{
		active: profile, store: store, phase: PhaseReady,
		runner: agent.New(agent.Config{Limits: profile.limits(config.Default().Compaction), Provider: provider, Store: store, Tools: tool.NewExecutor(codetools.Registry(nil), t.TempDir(), nil)}),
	}
	runDone := make(chan error, 1)
	go func() { runDone <- runtime.Run(context.Background(), "work", nil, func(agent.Event) {}) }()
	<-provider.started
	if err := runtime.Close(); err != nil {
		t.Fatal(err)
	}
	if err := <-runDone; !errors.Is(err, context.Canceled) {
		t.Fatalf("run error = %v", err)
	}
	if runtime.State().Phase != PhaseClosed {
		t.Fatalf("phase = %s", runtime.State().Phase)
	}
}

func TestCloseRefusesOperationsWhileTheRunWindsDown(t *testing.T) {
	store := testStore(t)
	profile := modelSpec{Model: config.Model{Name: "default", Type: "openai", ModelID: "model"}}
	provider := &windingProvider{started: make(chan struct{}), cancelled: make(chan struct{}), release: make(chan struct{})}
	runtime := &Runtime{
		active: profile, store: store, phase: PhaseReady,
		runner: agent.New(agent.Config{Limits: profile.limits(config.Default().Compaction), Provider: provider, Store: store, Tools: tool.NewExecutor(codetools.Registry(nil), t.TempDir(), nil)}),
	}
	runDone := make(chan error, 1)
	go func() { runDone <- runtime.Run(context.Background(), "work", nil, func(agent.Event) {}) }()
	<-provider.started
	closeDone := make(chan error, 1)
	go func() { closeDone <- runtime.Close() }()
	<-provider.cancelled
	if err := runtime.Run(context.Background(), "again", nil, func(agent.Event) {}); !errors.Is(err, ErrClosed) {
		t.Fatalf("run during close = %v, want ErrClosed", err)
	}
	if err := runtime.NewSession(); !errors.Is(err, ErrClosed) {
		t.Fatalf("new session during close = %v, want ErrClosed", err)
	}
	close(provider.release)
	if err := <-closeDone; err != nil {
		t.Fatal(err)
	}
	if err := <-runDone; !errors.Is(err, context.Canceled) {
		t.Fatalf("run error = %v", err)
	}
	if runtime.State().Phase != PhaseClosed {
		t.Fatalf("phase = %s", runtime.State().Phase)
	}
}

func TestSwitchModelPersistsDefaultModel(t *testing.T) {
	cfg := config.Default()
	cfg.Models = append(cfg.Models, config.Model{Name: "review", Type: "anthropic", ModelID: "claude", ContextWindowTokens: 100_000})
	dir := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(dir, "config.json"), Sessions: filepath.Join(dir, "sessions")}
	store := testStore(t)
	profile := modelSpec{Model: config.Model{Name: "default", Type: "openai", ModelID: "model"}}
	runtime := &Runtime{
		config: cfg, paths: paths,
		active: profile, store: store, phase: PhaseReady,
		createRunner: func(modelSpec, *session.Store) (*agent.Runner, error) { return new(agent.Runner), nil },
	}
	if err := runtime.SwitchModel("review"); err != nil {
		t.Fatal(err)
	}
	b, err := os.ReadFile(paths.ConfigFile)
	if err != nil {
		t.Fatal(err)
	}
	var saved config.Config
	if err := json.Unmarshal(b, &saved); err != nil {
		t.Fatal(err)
	}
	if saved.DefaultModel != "review" {
		t.Fatalf("saved default_model = %q, want review", saved.DefaultModel)
	}
}

func TestResumeSwitchesToPersistedSession(t *testing.T) {
	dir := t.TempDir()
	paths := config.Paths{Sessions: filepath.Join(dir, "sessions"), ConfigFile: filepath.Join(dir, "config.json")}
	cwd := t.TempDir()
	runtime, err := New(config.Default(), paths, cwd, "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	// A fresh session is empty and therefore not yet a resume target. Add a
	// message directly to make it persist, as a real turn would.
	if _, err := runtime.store.AppendMessage(session.Message{Role: session.RoleUser, Parts: []session.Part{{Type: session.PartText, Text: "hello"}}}); err != nil {
		t.Fatal(err)
	}
	original := runtime.SessionID()
	if original.IsZero() {
		t.Fatal("session with content has no session ID")
	}

	other, err := sessions.New(paths.Sessions, cwd, "test", "system", typedid.SessionID{})
	if err != nil {
		t.Fatal(err)
	}
	target := other.ID()
	if _, err := other.AppendMessage(session.Message{Role: session.RoleUser, Parts: []session.Part{{Type: session.PartText, Text: "resume me"}}}); err != nil {
		t.Fatal(err)
	}
	other.Close()

	if err := runtime.Resume(target); err != nil {
		t.Fatal(err)
	}
	if got := runtime.SessionID(); got != target {
		t.Fatalf("session ID = %s, want %s", got, target)
	}
	history := runtime.SessionHistory()
	if len(history) < 2 || history[len(history)-1].Message.Text() != "resume me" {
		t.Fatalf("resumed history = %#v", history)
	}
}

func TestResumeReportsPersistedContextUsage(t *testing.T) {
	dir := t.TempDir()
	paths := config.Paths{Sessions: filepath.Join(dir, "sessions"), ConfigFile: filepath.Join(dir, "config.json")}
	cwd := t.TempDir()
	cfg := configured("gpt-4o")
	runtime, err := New(cfg, paths, cwd, "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()

	other, err := sessions.New(paths.Sessions, cwd, "test", "system", typedid.SessionID{})
	if err != nil {
		t.Fatal(err)
	}
	target := other.ID()
	if _, err := other.AppendMessage(session.Message{Role: session.RoleUser, Parts: []session.Part{{Type: session.PartText, Text: "resume me"}}}); err != nil {
		t.Fatal(err)
	}
	if _, err := other.AppendMessage(session.Message{
		Role: session.RoleAssistant, Parts: []session.Part{{Type: session.PartText, Text: "done"}},
		Usage: &session.Usage{PromptTokens: 1200, CompletionTokens: 30, TotalTokens: 1230},
	}); err != nil {
		t.Fatal(err)
	}
	other.Close()

	if err := runtime.Resume(target); err != nil {
		t.Fatal(err)
	}
	tokens, ok := runtime.ContextUsage()
	if !ok || tokens != 1230 {
		t.Fatalf("ContextUsage = (%d, %v), want (1230, true)", tokens, ok)
	}
}

func TestResumeUnknownSessionKeepsCurrent(t *testing.T) {
	dir := t.TempDir()
	paths := config.Paths{Sessions: filepath.Join(dir, "sessions"), ConfigFile: filepath.Join(dir, "config.json")}
	runtime, err := New(config.Default(), paths, t.TempDir(), "test")
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	if _, err := runtime.store.AppendMessage(session.Message{Role: session.RoleUser, Parts: []session.Part{{Type: session.PartText, Text: "current"}}}); err != nil {
		t.Fatal(err)
	}
	original := runtime.SessionID()
	if original.IsZero() {
		t.Fatal("session with content has no session ID")
	}

	missing, err := typedid.ParseSessionID("ses_00000000000000000000")
	if err != nil {
		t.Fatal(err)
	}
	if err := runtime.Resume(missing); err == nil {
		t.Fatal("resuming a missing session succeeded")
	}
	if got := runtime.SessionID(); got != original {
		t.Fatalf("session changed after a failed resume: %s", got)
	}
}

func TestNewResumedIDOpensSpecificSession(t *testing.T) {
	dir := t.TempDir()
	paths := config.Paths{Sessions: filepath.Join(dir, "sessions"), ConfigFile: filepath.Join(dir, "config.json")}
	cwd := t.TempDir()
	store, err := sessions.New(paths.Sessions, cwd, "test", "system", typedid.SessionID{})
	if err != nil {
		t.Fatal(err)
	}
	id := store.ID()
	if _, err := store.AppendMessage(session.Message{Role: session.RoleUser, Parts: []session.Part{{Type: session.PartText, Text: "already here"}}}); err != nil {
		t.Fatal(err)
	}
	store.Close()

	runtime, err := NewResumedID(config.Default(), paths, cwd, "test", id)
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	if runtime.SessionID() != id {
		t.Fatalf("opened session %s, want %s", runtime.SessionID(), id)
	}
	if history := runtime.SessionHistory(); len(history) != 2 {
		t.Fatalf("resumed history length = %d, want 2", len(history))
	}
}

func TestNewResumedWithoutSessionsStartsFresh(t *testing.T) {
	dir := t.TempDir()
	paths := config.Paths{Sessions: filepath.Join(dir, "sessions"), ConfigFile: filepath.Join(dir, "config.json")}
	runtime, err := Start(config.Default(), paths, t.TempDir(), "test", Options{Resume: true})
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	// A zero ID alone would also hold if no session were opened at all, so the
	// fallback must show a real session rooted in its system prompt.
	if history := runtime.SessionHistory(); len(history) == 0 || history[0].Message == nil || history[0].Message.Role != session.RoleSystem {
		t.Fatalf("no fresh session was opened: %#v", history)
	}
	// The fallback session is empty, so it is not yet persisted or resumable.
	if !runtime.SessionID().IsZero() {
		t.Fatal("empty fallback session was reported as resumable")
	}
}

func TestCompactRefusesWhileRunning(t *testing.T) {
	store := testStore(t)
	runtime := &Runtime{
		active: modelSpec{Model: config.Model{Name: "default", Type: "openai", ModelID: "model"}},
		store:  store, phase: PhaseRunning,
	}
	if err := runtime.Compact(context.Background(), func(agent.Event) {}); !errors.Is(err, ErrBusy) {
		t.Fatalf("Compact error = %v, want ErrBusy", err)
	}
}

func testStore(t *testing.T) *session.Store {
	t.Helper()
	store, err := sessions.New(t.TempDir(), t.TempDir(), "test", "system", typedid.SessionID{})
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = store.Close() })
	return store
}

func TestIncognitoSavesNothingAndResumesNothing(t *testing.T) {
	dir := t.TempDir()
	paths := config.Paths{Sessions: filepath.Join(dir, "sessions"), ConfigFile: filepath.Join(dir, "config.json")}
	cwd := t.TempDir()
	saved, err := sessions.New(paths.Sessions, cwd, "test", "system", typedid.SessionID{})
	if err != nil {
		t.Fatal(err)
	}
	if _, err := saved.AppendMessage(session.TextMessage(session.RoleUser, "saved")); err != nil {
		t.Fatal(err)
	}
	saved.Close()

	if _, err := Start(configured("model"), paths, cwd, "test", Options{Incognito: true, Resume: true}); !errors.Is(err, ErrIncognito) {
		t.Fatalf("incognito resume: err = %v, want ErrIncognito", err)
	}
	runtime, err := Start(configured("model"), paths, cwd, "test", Options{Incognito: true})
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	if !runtime.Incognito() {
		t.Fatal("runtime does not report incognito")
	}
	if _, err := runtime.store.AppendMessage(session.TextMessage(session.RoleUser, "secret")); err != nil {
		t.Fatal(err)
	}
	if id := runtime.SessionID(); !id.IsZero() {
		t.Fatalf("incognito session reports resumable ID %s", id)
	}
	if env := runtime.jobs[runtime.store].Env(); !slices.Contains(env, "KON_INCOGNITO=1") {
		t.Fatalf("shell env = %v, want subagents kept incognito", env)
	}
	jobsDir := runtime.jobs[runtime.store].Dir()
	if _, err := runtime.Sessions(); !errors.Is(err, ErrIncognito) {
		t.Fatalf("Sessions: err = %v, want ErrIncognito", err)
	}
	if err := runtime.Resume(saved.ID()); !errors.Is(err, ErrIncognito) {
		t.Fatalf("Resume: err = %v, want ErrIncognito", err)
	}
	if err := runtime.NewSession(); err != nil {
		t.Fatal(err)
	}
	if _, err := runtime.store.AppendMessage(session.TextMessage(session.RoleUser, "another secret")); err != nil {
		t.Fatal(err)
	}
	if err := runtime.Close(); err != nil {
		t.Fatal(err)
	}
	summaries, err := sessions.Discover(paths.Sessions, cwd)
	if err != nil || len(summaries) != 1 || summaries[0].ID != saved.ID() {
		t.Fatalf("Discover = (%#v, %v), want only the saved session", summaries, err)
	}
	if _, err := os.Stat(jobsDir); !errors.Is(err, os.ErrNotExist) {
		t.Fatalf("incognito jobs directory %q survived close: %v", jobsDir, err)
	}
}

// The agent runs kon by name, so its shell must find this kon first rather
// than whichever PATH names.
func TestShellCommandsRunThisKon(t *testing.T) {
	root := t.TempDir()
	paths := config.Paths{ConfigFile: filepath.Join(root, "config.json"), Sessions: filepath.Join(root, "sessions"), DataDir: filepath.Join(root, "data")}
	runtime, err := Start(config.Default(), paths, t.TempDir(), "test", Options{})
	if err != nil {
		t.Fatal(err)
	}
	defer runtime.Close()
	jobs, err := runtime.jobsFor(runtime.store)
	if err != nil {
		t.Fatal(err)
	}
	var path string
	for _, variable := range jobs.Env() {
		if value, ok := strings.CutPrefix(variable, "PATH="); ok {
			path = value
		}
	}
	first, _, _ := strings.Cut(path, string(os.PathListSeparator))
	if !strings.HasPrefix(first, paths.DataDir) {
		t.Fatalf("PATH starts with %q, not a directory under %q", first, paths.DataDir)
	}
	executable, err := os.Executable()
	if err != nil {
		t.Fatal(err)
	}
	entries, err := os.ReadDir(first)
	if err != nil || len(entries) != 1 {
		t.Fatalf("PATH directory holds %v, %v; want only kon", entries, err)
	}
	got, err := os.Stat(filepath.Join(first, entries[0].Name()))
	want, _ := os.Stat(executable)
	if err != nil || !os.SameFile(got, want) {
		t.Fatalf("kon on PATH is not this executable: %v", err)
	}
}
