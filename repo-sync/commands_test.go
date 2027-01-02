package main

import (
	"crypto/ecdsa"
	"crypto/elliptic"
	"crypto/rand"
	"crypto/x509"
	"encoding/json"
	"encoding/pem"
	"fmt"
	"math/big"
	"net"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"testing"
	"time"
)

// fakeSyncthing keeps folders in memory and answers the calls repo-sync makes.
type fakeSyncthing struct {
	*httptest.Server
	mu       sync.Mutex
	id       string
	devices  []device
	folders  []folder
	scans    []string
	failPost bool
	events   func(since string) string
	status   func() string
	scan     func()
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
	case route == "GET db/status" && s.status != nil:
		fmt.Fprint(w, s.status())
	case route == "GET db/status":
		fmt.Fprint(w, `{"state":"idle"}`)
	case route == "GET db/completion":
		fmt.Fprint(w, `{"needItems":0}`)
	case route == "GET config/devices":
		json.NewEncoder(w).Encode(s.devices)
	case route == "GET system/connections":
		fmt.Fprint(w, `{"connections":{"HUB":{"connected":true}}}`)
	case route == "GET events/disk":
		fmt.Fprint(w, s.events(r.URL.Query().Get("since")))
	case route == "POST db/scan":
		s.scans = append(s.scans, r.URL.Query().Get("folder"))
		if s.scan != nil {
			s.scan()
		}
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

	devices := []device{{DeviceID: "HUB", Name: "sam"}, {DeviceID: "ME", Name: "me"}}
	local, hub = &fakeSyncthing{id: "ME", devices: devices}, &fakeSyncthing{id: "HUB", devices: devices}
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

	socket, err := net.Listen("unix", filepath.Join(hubHome, state, "gui.sock"))
	if err != nil {
		t.Fatal(err)
	}
	hub.Server = &httptest.Server{Listener: socket, Config: &http.Server{Handler: hub}}
	hub.Start()
	t.Cleanup(hub.Close)

	write(filepath.Join(home, ".config/repo-sync/config"), "[repo-sync]\nhub = sam\nfolder = ~/Code\nhubFolder = ~/code\n", 0o644)

	t.Setenv("HOME", home)
	t.Setenv("PATH", bin+":"+os.Getenv("PATH"))
	if err := saveGlobalRules(); err != nil {
		t.Fatal(err)
	}
	return local, hub
}

// Files must not leave this computer before join has the ignore rules.
func TestJoinSendsNothingBeforeTheRulesAreThere(t *testing.T) {
	local, hub := startFakes(t)
	hub.folders = []folder{{ID: "proj", Label: "proj" + managedLabel, Path: "~/code/proj", Devices: []folderDevice{{DeviceID: "HUB"}, {DeviceID: "OTHER"}}}}
	repo := filepath.Join(os.Getenv("HOME"), "Code", "proj")
	arrived := false
	local.status = func() string {
		if local.folders[0].Type != "receiveonly" || local.folders[0].MarkerName != ".stignore" {
			t.Error("Syncthing could send files during the join")
		}
		if _, err := os.Stat(filepath.Join(repo, ".stignore")); err != nil {
			t.Error("Syncthing got the folder before it had any rules")
		}
		if !arrived {
			arrived = true
			git(".", "init", "-q", repo)
			os.WriteFile(filepath.Join(repo, ".gitignore"), []byte("secret\n"), 0o644)
			return `{"state":"syncing","globalFiles":1,"needTotalItems":1}`
		}
		return `{"state":"idle","globalFiles":1}`
	}
	if err := run([]string{"join", "proj"}); err != nil {
		t.Fatal(err)
	}
	if text, _ := os.ReadFile(filepath.Join(repo, ".stignore")); !strings.Contains(string(text), "\nsecret\n") {
		t.Errorf("the rules are not in place: %s", text)
	}
	if got := local.folders[0].Type; got != "sendreceive" {
		t.Errorf("the folder stays %s", got)
	}
	if len(hub.folders[0].Devices) != 3 {
		t.Error("the hub shares with", hub.folders[0].Devices)
	}
}

// startJoinTest shares "proj" on the hub. Its files arrive with the first
// status call here, after which nothing is missing.
func startJoinTest(t *testing.T) (local, hub *fakeSyncthing, repo string) {
	t.Helper()
	local, hub = startFakes(t)
	hub.folders = []folder{{ID: "proj", Label: "proj" + managedLabel, Path: "~/code/proj", Devices: []folderDevice{{DeviceID: "HUB"}}}}
	repo = filepath.Join(os.Getenv("HOME"), "Code", "proj")
	local.status = func() string {
		git(".", "init", "-q", repo)
		return `{"state":"idle","globalFiles":1}`
	}
	return local, hub, repo
}

func TestJoinWorksAgainAfterAFailure(t *testing.T) {
	local, hub, _ := startJoinTest(t)
	local.failPost = true
	if err := run([]string{"join", "proj"}); err == nil || len(hub.folders[0].Devices) != 1 {
		t.Error("join reported success, or the hub still shares with this computer:", err)
	}
	local.failPost = false
	if err := run([]string{"join", "proj"}); err != nil {
		t.Error("join does not work again:", err)
	}
}

func TestJoinContinuesWhereItStopped(t *testing.T) {
	local, hub, repo := startJoinTest(t)
	os.MkdirAll(repo, 0o755)
	os.WriteFile(filepath.Join(repo, ".stignore"), []byte(stignoreHeader+"\n"), 0o644)
	os.WriteFile(filepath.Join(repo, "arrived"), nil, 0o644)
	local.folders = []folder{{ID: "proj", Label: "proj" + managedLabel, Type: "receiveonly", Path: repo}}
	hub.folders[0].Path = "~/elsewhere" // the first join named the place here
	if err := run([]string{"refresh"}); err != nil {
		t.Error("refresh does not leave the unfinished join alone:", err)
	}
	if err := run([]string{"join", "proj"}); err != nil || local.folders[0].Type != "sendreceive" {
		t.Error("join did not finish:", err)
	}
}

func TestRepositoryHasTheSamePlaceOnEveryComputer(t *testing.T) {
	local, hub := startFakes(t)
	code := filepath.Join(os.Getenv("HOME"), "Code")
	repo := filepath.Join(code, "group", "proj")
	if _, err := git(".", "init", "-q", repo); err != nil {
		t.Fatal(err)
	}
	if err := run([]string{"add", repo}); err != nil {
		t.Fatal(err)
	}
	if hub.folders[0].ID != "proj" || hub.folders[0].Path != "~/code/group/proj" {
		t.Errorf("the hub has %s in %s", hub.folders[0].ID, hub.folders[0].Path)
	}

	// Now act as another computer, which has nothing yet.
	local.folders = nil
	if err := os.RemoveAll(code); err != nil {
		t.Fatal(err)
	}
	local.status = func() string {
		git(".", "init", "-q", repo)
		return `{"state":"idle","globalFiles":1}`
	}
	if err := run([]string{"join", "proj"}); err != nil {
		t.Fatal(err)
	}
	if local.folders[0].Path != repo {
		t.Error("joined into", local.folders[0].Path)
	}
}

func TestChosenPlace(t *testing.T) {
	local, hub := startFakes(t)
	home := os.Getenv("HOME")
	repo := newRepo(t, map[string]string{"x": ""})
	name := filepath.Base(repo)
	// The shell expands "~" before repo-sync sees it.
	if err := run([]string{"add", repo, home + "/my/notes"}); err != nil {
		t.Fatal(err)
	}
	if hub.folders[0].Path != "~/my/notes" {
		t.Error("the hub has it in", hub.folders[0].Path)
	}

	local.folders = nil
	if err := run([]string{"join", name}); err == nil {
		t.Error("join did not ask where to put a repository from outside the default folder")
	}
	other := filepath.Join(home, "Notes")
	local.status = func() string {
		git(".", "init", "-q", other)
		return `{"state":"idle","globalFiles":1}`
	}
	if err := run([]string{"join", name, other}); err != nil || local.folders[0].Path != other {
		t.Error("join did not use the chosen place:", err)
	}
}

func TestAddRefusesPlacesTheHubShellWouldChange(t *testing.T) {
	_, hub := startFakes(t)
	repo := newRepo(t, map[string]string{"x": ""})
	for _, place := range []string{"notes", "~/a b", "~/$(x)", "/a;b", "~/../x"} {
		if err := run([]string{"add", repo, place}); err == nil || len(hub.folders) != 0 {
			t.Errorf("accepted %q", place)
		}
	}
}

// The background job depends on refresh. If a mistake in the settings stopped
// it, newly ignored files would sync.
func TestRefreshWorksWithoutSettings(t *testing.T) {
	startFakes(t)
	if err := os.Remove(filepath.Join(os.Getenv("HOME"), ".config/repo-sync/config")); err != nil {
		t.Fatal(err)
	}
	if err := run([]string{"refresh"}); err != nil {
		t.Error(err)
	}
	if err := run([]string{"status"}); err == nil || !strings.Contains(err.Error(), ".config/repo-sync/config") {
		t.Error("the missing settings file was not reported:", err)
	}
}

func TestMistakesInTheSettingsAreExplained(t *testing.T) {
	startFakes(t)
	file := filepath.Join(os.Getenv("HOME"), ".config/repo-sync/config")
	for text, want := range map[string]string{
		"[repo-sync]\nhub = sam\nhubFolder ~/code\n":                  "bad config line 3",
		"[repo-sync]\nhub = sam\nhubFolder = ~/code\nfolder = Code\n": "has to start with ~/ or /",
		"[repo-sync]\nhub = sam\nhubFolder = ~/code\nfolder = ~\n":    "has to start with ~/ or /",
	} {
		if err := os.WriteFile(file, []byte(text), 0o644); err != nil {
			t.Fatal(err)
		}
		if err := run([]string{"status"}); err == nil || !strings.Contains(err.Error(), want) {
			t.Errorf("%q gives %v", text, err)
		}
	}
}

func TestJoinStaysBelowCode(t *testing.T) {
	for _, path := range []string{"~/code/../.ssh", "~/code/", "/etc", ""} {
		local, hub, _ := startJoinTest(t)
		hub.folders[0].Path = path
		if err := run([]string{"join", "proj"}); err == nil || len(local.folders) != 0 {
			t.Errorf("joined a folder that the hub keeps in %q: %v", path, err)
		}
	}
}

func TestJoinKeepsExistingFiles(t *testing.T) {
	local, hub := startFakes(t)
	hub.folders = []folder{{ID: "proj", Label: "proj" + managedLabel, Path: "~/code/proj"}}
	repo := filepath.Join(os.Getenv("HOME"), "Code", "proj")
	os.MkdirAll(repo, 0o755)
	os.WriteFile(filepath.Join(repo, "mine"), nil, 0o644)
	if err := run([]string{"join", "proj"}); err == nil {
		t.Error("join accepted a folder with files in it")
	}
	if len(local.folders) != 0 || len(hub.folders[0].Devices) != 0 {
		t.Error("join changed something")
	}
}

func TestAddNeedsSetup(t *testing.T) {
	local, hub := startFakes(t)
	local.devices = nil
	if err := run([]string{"add", newRepo(t, map[string]string{"x": ""})}); err == nil {
		t.Error("add reported success, but nothing would sync")
	}
	if len(local.folders)+len(hub.folders) != 0 {
		t.Error("add changed something")
	}
}

func TestAddUndoesItselfWhenTheHubFails(t *testing.T) {
	local, hub := startFakes(t)
	hub.failPost = true
	repo := newRepo(t, map[string]string{"x": ""})
	if err := run([]string{"add", repo}); err == nil {
		t.Fatal("add reported success")
	}
	if len(local.folders) != 0 {
		t.Error("Syncthing here still has the folder")
	}
	hub.failPost = false
	if err := run([]string{"add", repo}); err != nil {
		t.Error("add does not work again:", err)
	}
}

// Another computer that joins before the first scan is done gets half of the
// repository, and git there shows the rest as deleted.
func TestAddSharesOnlyAfterTheFirstScan(t *testing.T) {
	local, hub := startFakes(t)
	local.scan = func() {
		if len(hub.folders) != 0 {
			t.Error("the hub has the folder before the scan is done")
		}
	}
	if err := run([]string{"add", newRepo(t, map[string]string{"x": ""})}); err != nil {
		t.Fatal(err)
	}
	if len(local.scans) != 1 || len(hub.folders) != 1 {
		t.Errorf("scans = %v, folders on the hub = %v", local.scans, hub.folders)
	}
	if local.folders[0].MarkerName != ".stignore" {
		t.Error("Syncthing would keep running without .stignore")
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

// setup turns on https, so every call has to work with it. The API key must
// not go to another program that answers on Syncthing's port.
func TestLocalAPITrustsOnlySyncthingsCertificate(t *testing.T) {
	local, _ := startFakes(t)
	server := httptest.NewTLSServer(local)
	t.Cleanup(server.Close)
	dir := filepath.Join(os.Getenv("HOME"), ".local/state/syncthing")
	use := func(certificate []byte) {
		config := `<c><gui tls="true"><address>` + server.Listener.Addr().String() + `</address><apikey>key-ME</apikey></gui></c>`
		os.WriteFile(filepath.Join(dir, "config.xml"), []byte(config), 0o600)
		os.WriteFile(filepath.Join(dir, "https-cert.pem"), pem.EncodeToMemory(&pem.Block{Type: "CERTIFICATE", Bytes: certificate}), 0o600)
	}
	use(server.Certificate().Raw)
	if id, err := deviceID(localAPI); id != "ME" {
		t.Error("https does not work:", err)
	}

	key, err := ecdsa.GenerateKey(elliptic.P256(), rand.Reader)
	if err != nil {
		t.Fatal(err)
	}
	template := &x509.Certificate{SerialNumber: big.NewInt(1), DNSNames: server.Certificate().DNSNames, NotAfter: time.Now().Add(time.Hour)}
	other, err := x509.CreateCertificate(rand.Reader, template, template, &key.PublicKey, key)
	if err != nil {
		t.Fatal(err)
	}
	use(other)
	if _, err := deviceID(localAPI); err == nil {
		t.Error("sent the API key to a server with another certificate")
	}
}

// Tailscale can hold an ssh connection until you sign in through a link that
// ssh prints. Without the link, repo-sync would seem to hang.
func TestSignInLinkIsShownWhileTheHubWaits(t *testing.T) {
	startFakes(t)
	bin, _, _ := strings.Cut(os.Getenv("PATH"), ":")
	ssh, signedIn := filepath.Join(bin, "ssh"), filepath.Join(bin, "signed-in")
	script := "#!/bin/sh\necho 'To authenticate, visit: LINK' >&2\nwhile [ ! -e " + signedIn + " ]; do sleep 0.05; done\necho connected\n"
	if err := os.WriteFile(ssh, []byte(script), 0o755); err != nil {
		t.Fatal(err)
	}
	shown, screen, err := os.Pipe()
	if err != nil {
		t.Fatal(err)
	}
	defer func(stderr *os.File) { os.Stderr = stderr }(os.Stderr)
	os.Stderr = screen
	shown.SetReadDeadline(time.Now().Add(5 * time.Second))

	done := make(chan string, 1)
	go func() {
		out, err := onHub("true", "")
		done <- fmt.Sprint(string(out), err)
	}()
	text := make([]byte, 100)
	n, err := shown.Read(text)
	if err != nil || !strings.Contains(string(text[:n]), "LINK") {
		t.Errorf("the link was not shown while ssh waited: %q, %v", text[:n], err)
	}
	if err := os.WriteFile(signedIn, nil, 0o644); err != nil {
		t.Fatal(err)
	}
	if got := <-done; got != "connected\n<nil>" {
		t.Errorf("after signing in: %q", got)
	}
}
