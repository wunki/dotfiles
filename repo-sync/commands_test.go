package main

import (
	"encoding/json"
	"fmt"
	"net"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"testing"
)

// fakeSyncthing keeps folders in memory and answers the calls repo-sync makes.
type fakeSyncthing struct {
	*httptest.Server
	mu       sync.Mutex
	id       string
	folders  []folder
	scans    []string
	failPost bool
	events   func(since string) string
}

func (s *fakeSyncthing) ServeHTTP(w http.ResponseWriter, r *http.Request) {
	s.mu.Lock()
	defer s.mu.Unlock()
	if r.Header.Get("X-API-Key") != "key-"+s.id {
		http.Error(w, "wrong key", http.StatusForbidden)
		return
	}
	route := r.Method + " " + strings.TrimPrefix(r.URL.Path, "/rest/")
	switch {
	case route == "GET system/status":
		fmt.Fprintf(w, `{"myID":%q}`, s.id)
	case route == "GET config/folders":
		json.NewEncoder(w).Encode(s.folders)
	case route == "GET db/status":
		fmt.Fprint(w, `{"state":"idle"}`)
	case route == "GET events/disk":
		fmt.Fprint(w, s.events(r.URL.Query().Get("since")))
	case route == "POST db/scan":
		s.scans = append(s.scans, r.URL.Query().Get("folder"))
	case route == "POST config/folders" && !s.failPost:
		var f folder
		if err := json.NewDecoder(r.Body).Decode(&f); err != nil {
			http.Error(w, err.Error(), http.StatusBadRequest)
			return
		}
		s.folders = append(s.folders, f)
	case strings.HasPrefix(route, "DELETE config/folders/"):
		id := filepath.Base(r.URL.Path)
		var rest []folder
		for _, f := range s.folders {
			if f.ID != id {
				rest = append(rest, f)
			}
		}
		s.folders = rest
	case strings.HasPrefix(route, "PATCH config/folders/"):
		for i := range s.folders {
			if s.folders[i].ID == filepath.Base(r.URL.Path) {
				json.NewDecoder(r.Body).Decode(&s.folders[i])
			}
		}
	default:
		http.Error(w, "refused", http.StatusInternalServerError)
	}
}

// startFakes runs a Syncthing for this computer and one for the hub. The hub
// listens on a socket, and a fake ssh runs the real hub script against it.
func startFakes(t *testing.T) (local, hub *fakeSyncthing) {
	t.Helper()
	root, err := os.MkdirTemp("/tmp", "rs") // socket paths must stay short
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { os.RemoveAll(root) })
	home, hubHome, bin := filepath.Join(root, "h"), filepath.Join(root, "s"), filepath.Join(root, "bin")
	const state = ".local/state/syncthing"

	local, hub = &fakeSyncthing{id: "ME"}, &fakeSyncthing{id: "HUB"}
	local.Server = httptest.NewServer(local)
	t.Cleanup(local.Close)
	write := func(file, text string, mode os.FileMode) {
		t.Helper()
		if err := os.MkdirAll(filepath.Dir(file), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(file, []byte(text), mode); err != nil {
			t.Fatal(err)
		}
	}
	config := "<configuration>\n<gui>\n<address>%s</address>\n<apikey>key-%s</apikey>\n</gui>\n</configuration>\n"
	write(filepath.Join(home, state, "config.xml"), fmt.Sprintf(config, strings.TrimPrefix(local.URL, "http://"), "ME"), 0o600)
	write(filepath.Join(hubHome, state, "config.xml"), fmt.Sprintf(config, "gui.sock", "HUB"), 0o600)
	write(filepath.Join(bin, "ssh"), "#!/bin/sh\nfor last; do :; done\nexport HOME="+hubHome+"\neval \"$last\"\n", 0o755)
	write(filepath.Join(bin, "security"), "#!/bin/sh\necho test-password\n", 0o755)

	socket, err := net.Listen("unix", filepath.Join(hubHome, state, "gui.sock"))
	if err != nil {
		t.Fatal(err)
	}
	hub.Server = &httptest.Server{Listener: socket, Config: &http.Server{Handler: hub}}
	hub.Start()
	t.Cleanup(hub.Close)

	t.Setenv("HOME", home)
	t.Setenv("PATH", bin+":"+os.Getenv("PATH"))
	if err := saveGlobalRules(); err != nil {
		t.Fatal(err)
	}
	return local, hub
}

func TestAddDecidesWhatTheHubCanRead(t *testing.T) {
	for _, c := range []struct {
		remote, flag string
		encrypted    bool
	}{
		{"git@github.com:wunki/a.git", "", false},
		{"git@github.com:workera-ai/a.git", "", true},
		{"https://github.com/Workera-AI/a/", "", true},
		{"git@github.com:workera-ai/a.git", "--plain", false},
		{"git@github.com:wunki/a.git", "--encrypted", true},
	} {
		t.Run(c.remote+c.flag, func(t *testing.T) {
			local, hub := startFakes(t)
			repo := newRepo(t, map[string]string{"x": ""})
			// upstream, because a personal fork has its owner in origin.
			if _, err := git(repo, "remote", "add", "upstream", c.remote); err != nil {
				t.Fatal(err)
			}
			args := []string{"add", repo}
			if c.flag != "" {
				args = append(args, c.flag)
			}
			if err := run(args); err != nil {
				t.Fatal(err)
			}
			if got := hub.folders[0].Type == "receiveencrypted"; got != c.encrypted {
				t.Errorf("hub stores it encrypted = %v, want %v", got, c.encrypted)
			}
			if got := local.folders[0].encrypted(); got != c.encrypted {
				t.Errorf("this computer encrypts it = %v, want %v", got, c.encrypted)
			}
			if hub.folders[0].encrypted() {
				t.Error("the hub was given the password")
			}
			if local.folders[0].MarkerName != ".stignore" {
				t.Error("Syncthing would keep running without .stignore")
			}
		})
	}
}

func TestAddUndoesTheHubWhenThisComputerFails(t *testing.T) {
	local, hub := startFakes(t)
	local.failPost = true
	repo := newRepo(t, map[string]string{"x": ""})
	if err := run([]string{"add", repo}); err == nil {
		t.Fatal("add reported success")
	}
	if len(hub.folders) != 0 {
		t.Error("the hub still has the folder")
	}
	local.failPost = false
	if err := run([]string{"add", repo}); err != nil {
		t.Error("add does not work again:", err)
	}
}

func TestAddKeepsHandWrittenStignore(t *testing.T) {
	_, hub := startFakes(t)
	repo := newRepo(t, map[string]string{"x": "", ".stignore": "mine\n"})
	if err := run([]string{"add", repo}); err == nil {
		t.Error("add accepted it")
	}
	if text, _ := os.ReadFile(filepath.Join(repo, ".stignore")); string(text) != "mine\n" || len(hub.folders) != 0 {
		t.Error("add changed something")
	}
}

func TestRemoveLeavesOtherComputersSharing(t *testing.T) {
	for _, others := range []int{0, 1} {
		local, hub := startFakes(t)
		repo := newRepo(t, map[string]string{"x": ""})
		if err := run([]string{"add", repo}); err != nil {
			t.Fatal(err)
		}
		if others == 1 {
			hub.folders[0].Devices = append(hub.folders[0].Devices, folderDevice{DeviceID: "OTHER"})
		}
		if err := run([]string{"remove", filepath.Base(repo)}); err != nil {
			t.Fatal(err)
		}
		if len(local.folders) != 0 || len(hub.folders) != others {
			t.Errorf("with %d other computers: %d folders here, %d on the hub", others, len(local.folders), len(hub.folders))
		}
		if others == 1 && len(hub.folders[0].Devices) != 2 {
			t.Error("the hub still shares with this computer:", hub.folders[0].Devices)
		}
	}
}

func TestWatchKeepsRulesCurrent(t *testing.T) {
	local, _ := startFakes(t)
	repo := newRepo(t, map[string]string{".gitignore": ".env\n", "x": ""})
	moved := t.TempDir()
	local.folders = []folder{
		{ID: "moved", Path: moved, Label: "moved" + managedLabel},
		{ID: "repo", Path: repo, Label: "repo" + managedLabel},
	}
	stignore := filepath.Join(repo, ".stignore")
	rules := func() string { text, _ := os.ReadFile(stignore); return string(text) }
	step := 0
	local.events = func(since string) string {
		switch step++; step {
		case 1:
			return `[{"id":7}]`
		case 2:
			if since != "7" || !strings.Contains(rules(), "\n.env\n") {
				t.Errorf("no rules at the start, or wrong position %s", since)
			}
			os.WriteFile(filepath.Join(repo, ".gitignore"), []byte("new-rule\n"), 0o644)
			return `[{"id":8,"data":{"folder":"repo","path":".gitignore"}}]`
		case 3:
			if !strings.Contains(rules(), "\nnew-rule\n") {
				t.Error("the changed .gitignore was not picked up")
			}
			os.Remove(stignore)
			return `[]`
		case 4:
			if rules() == "" {
				t.Error(".stignore was not restored")
			}
		}
		return "stop"
	}
	if err := followEvents(); err == nil {
		t.Error("watch ended without an error")
	}
	if len(local.scans) != 3 {
		t.Errorf("scans = %v, want one per change", local.scans)
	}
	if _, err := os.Stat(filepath.Join(moved, ".stignore")); err == nil {
		t.Error("watch wrote rules where the repository is gone")
	}
}
