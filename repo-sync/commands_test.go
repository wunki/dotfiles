package main

import (
	"crypto/ecdsa"
	"crypto/elliptic"
	"crypto/rand"
	"crypto/x509"
	"encoding/json"
	"encoding/pem"
	"errors"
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
	refused  bool // the hub rejects this computer's encryption password
	events   func(since string) string
	status   func() string
	scan     func()
	post     func()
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
	case route == "GET events" && s.refused:
		fmt.Fprint(w, `[{"time":"2999-01-01T00:00:00Z","data":{"error":"handling cluster-config: different encryption passwords used"}}]`)
	case route == "GET events":
		fmt.Fprint(w, `[]`)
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
		if s.post != nil {
			s.post()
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
	write(filepath.Join(bin, "security"), "#!/bin/sh\necho \"${PASSWORD-test-password}\"\n", 0o755)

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

func TestAddEncryptsOnlyWhenAsked(t *testing.T) {
	for _, encrypted := range []bool{false, true} {
		local, hub := startFakes(t)
		args := []string{"add", newRepo(t, map[string]string{"x": ""})}
		if encrypted {
			args = append(args, "--encrypted")
		}
		if err := run(args); err != nil {
			t.Fatal(err)
		}
		if got := hub.folders[0].Type == encryptedType; got != encrypted {
			t.Errorf("hub stores it encrypted = %v, want %v", got, encrypted)
		}
		if got := local.folders[0].Devices[1].EncryptionPassword != ""; got != encrypted {
			t.Errorf("this computer encrypts it = %v, want %v", got, encrypted)
		}
		for _, d := range hub.folders[0].Devices {
			if d.EncryptionPassword != "" {
				t.Error("the hub was given the password")
			}
		}
		if local.folders[0].MarkerName != ".stignore" {
			t.Error("Syncthing would keep running without .stignore")
		}
	}
}

// Files must not leave this computer before join has the ignore rules.
func TestJoinSendsNothingBeforeTheRulesAreThere(t *testing.T) {
	local, hub := startFakes(t)
	hub.folders = []folder{{ID: "proj", Label: "proj" + managedLabel, Devices: []folderDevice{{DeviceID: "HUB"}, {DeviceID: "OTHER"}}}}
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
func startJoinTest(t *testing.T, hubType string) (local, hub *fakeSyncthing, repo string) {
	t.Helper()
	local, hub = startFakes(t)
	hub.folders = []folder{{ID: "proj", Label: "proj" + managedLabel, Type: hubType, Devices: []folderDevice{{DeviceID: "HUB"}}}}
	repo = filepath.Join(os.Getenv("HOME"), "Code", "proj")
	local.status = func() string {
		git(".", "init", "-q", repo)
		return `{"state":"idle","globalFiles":1}`
	}
	return local, hub, repo
}

func TestJoinWorksAgainAfterAFailure(t *testing.T) {
	local, hub, _ := startJoinTest(t, "sendreceive")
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
	local, _, repo := startJoinTest(t, "sendreceive")
	os.MkdirAll(repo, 0o755)
	os.WriteFile(filepath.Join(repo, ".stignore"), []byte(stignoreHeader+"\n"), 0o644)
	os.WriteFile(filepath.Join(repo, "arrived"), nil, 0o644)
	local.folders = []folder{{ID: "proj", Label: "proj" + managedLabel, Type: "receiveonly", Path: repo}}
	if err := run([]string{"refresh"}); err != nil {
		t.Error("refresh does not leave the unfinished join alone:", err)
	}
	if err := run([]string{"join", "proj"}); err != nil || local.folders[0].Type != "sendreceive" {
		t.Error("join did not finish:", err)
	}
}

// Until the join is undone, a wrong password stops every other repository too.
func TestJoinUndoesItselfAfterAWrongPassword(t *testing.T) {
	local, hub, repo := startJoinTest(t, encryptedType)
	hub.folders[0].Devices = append(hub.folders[0].Devices, folderDevice{DeviceID: "OTHER"})
	local.refused = true
	local.status = func() string { return `{"state":"idle"}` }
	if err := run([]string{"join", "proj"}); !errors.Is(err, errWrongPassword) {
		t.Error("the wrong password was not reported:", err)
	}
	if _, err := os.Stat(repo); err == nil || len(local.folders) != 0 || len(hub.folders[0].Devices) != 2 {
		t.Error("the join was not undone")
	}
}

func TestJoinKeepsExistingFiles(t *testing.T) {
	local, hub := startFakes(t)
	hub.folders = []folder{{ID: "proj", Label: "proj" + managedLabel}}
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

// An empty password tells Syncthing not to encrypt.
func TestAddRefusesAnEmptyPassword(t *testing.T) {
	local, hub := startFakes(t)
	t.Setenv("PASSWORD", "")
	if err := run([]string{"add", "--encrypted", newRepo(t, map[string]string{"x": ""})}); err == nil {
		t.Error("add accepted an empty password")
	}
	if len(local.folders)+len(hub.folders) != 0 {
		t.Error("the repository is shared without encryption")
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
// repository. And a hub that gets the folder after sharing started here never
// hears the encryption password, and stores nothing.
func TestAddScansThenTellsTheHubThenShares(t *testing.T) {
	local, hub := startFakes(t)
	local.scan = func() {
		if len(hub.folders) != 0 {
			t.Error("the hub has the folder before the scan is done")
		}
	}
	hub.post = func() {
		if len(local.scans) == 0 || len(local.folders[0].Devices) != 1 {
			t.Error("this computer did not scan, or shared before the hub has the folder")
		}
	}
	if err := run([]string{"add", newRepo(t, map[string]string{"x": ""})}); err != nil {
		t.Fatal(err)
	}
	if len(hub.folders) != 1 || len(local.folders[0].Devices) != 2 {
		t.Error("the repository is not shared")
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
