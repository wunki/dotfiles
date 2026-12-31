package main

import (
	"bytes"
	"crypto/rand"
	"encoding/json"
	"encoding/xml"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"net/http"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"
	"time"
)

const keychainItem = "repo-sync-encryption"

type folderDevice struct {
	DeviceID           string `json:"deviceID"`
	EncryptionPassword string `json:"encryptionPassword,omitempty"`
}

// folder holds the settings this tool sets. Syncthing fills in the rest from
// the folder defaults of the computer it runs on.
type folder struct {
	ID      string         `json:"id"`
	Label   string         `json:"label"`
	Path    string         `json:"path"`
	Type    string         `json:"type,omitempty"`
	Devices []folderDevice `json:"devices"`
	// Syncthing stops a folder when its marker is missing.
	MarkerName string `json:"markerName,omitempty"`
}

// Labels tell repo-sync's folders from others, and record that the user chose
// --plain. Nothing inside the repository could: "git clean -x" deletes it.
const (
	managedLabel = " (repo-sync)"
	plainLabel   = " (repo-sync --plain)"
)

func (f folder) managed() bool {
	return strings.HasSuffix(f.Label, managedLabel) || strings.HasSuffix(f.Label, plainLabel)
}

func (f folder) encrypted() bool {
	return slices.ContainsFunc(f.Devices, func(d folderDevice) bool { return d.EncryptionPassword != "" })
}

// api sends one request to a Syncthing instance. body and reply may be nil.
type api func(method, path string, body, reply any) error

func deviceID(call api) (string, error) {
	var status struct {
		MyID string `json:"myID"`
	}
	err := call("GET", "system/status", nil, &status)
	return status.MyID, err
}

func managedFolders(call api) ([]folder, error) {
	var folders []folder
	if err := call("GET", "config/folders", nil, &folders); err != nil {
		return nil, err
	}
	return slices.DeleteFunc(folders, func(f folder) bool { return !f.managed() }), nil
}

func findManaged(call api, id string) (*folder, error) {
	folders, err := managedFolders(call)
	if err != nil {
		return nil, err
	}
	i := slices.IndexFunc(folders, func(f folder) bool { return f.ID == id })
	if i < 0 {
		return nil, nil
	}
	return &folders[i], nil
}

// localConfig is the part of Syncthing's config.xml that reaches its API.
type localConfig struct {
	Address string `xml:"gui>address"`
	APIKey  string `xml:"gui>apikey"`
}

func readLocalConfig() (localConfig, error) {
	home := os.Getenv("HOME")
	for _, dir := range []string{"Library/Application Support/Syncthing", ".local/state/syncthing", ".config/syncthing"} {
		file := filepath.Join(home, dir, "config.xml")
		text, err := os.ReadFile(file)
		if errors.Is(err, fs.ErrNotExist) {
			continue
		}
		if err != nil {
			return localConfig{}, err
		}
		var config localConfig
		if err := xml.Unmarshal(text, &config); err != nil {
			return localConfig{}, fmt.Errorf("read %s: %w", file, err)
		}
		return config, nil
	}
	return localConfig{}, errors.New("Syncthing has no config on this computer; install and start it first")
}

func localAPI(method, path string, body, reply any) error {
	config, err := readLocalConfig()
	if err != nil {
		return err
	}
	var payload io.Reader
	if body != nil {
		text, err := json.Marshal(body)
		if err != nil {
			return err
		}
		payload = bytes.NewReader(text)
	}
	request, err := http.NewRequest(method, "http://"+config.Address+"/rest/"+path, payload)
	if err != nil {
		return err
	}
	request.Header.Set("X-API-Key", config.APIKey)
	client := http.Client{Timeout: 10 * time.Minute} // a scan answers when it is done
	response, err := client.Do(request)
	if err != nil {
		return fmt.Errorf("local Syncthing does not answer: %w", err)
	}
	defer response.Body.Close()
	text, err := io.ReadAll(response.Body)
	if err != nil {
		return fmt.Errorf("local Syncthing, %s %s: %w", method, path, err)
	}
	if response.StatusCode != http.StatusOK {
		return fmt.Errorf("local Syncthing refused %s %s: %s: %s", method, path, response.Status, bytes.TrimSpace(text))
	}
	return decode(text, reply)
}

func decode(text []byte, reply any) error {
	if reply == nil {
		return nil
	}
	return json.Unmarshal(text, reply)
}

// onHub runs a shell script on the hub and returns its output.
func onHub(script, stdin string) ([]byte, error) {
	cmd := exec.Command("ssh", "-o", "BatchMode=yes", "-o", "ConnectTimeout=10", hub, "sh -c "+shellQuote(script))
	cmd.Stdin = strings.NewReader(stdin)
	var stderr bytes.Buffer
	cmd.Stderr = &stderr
	out, err := cmd.Output()
	if err != nil {
		return nil, fmt.Errorf("command on %s: %w: %s%s", hub, err, bytes.TrimSpace(stderr.Bytes()), bytes.TrimSpace(out))
	}
	return out, nil
}

func shellQuote(s string) string { return "'" + strings.ReplaceAll(s, "'", `'\''`) + "'" }

// hubAPI runs the request on the hub over SSH, because the API there is a
// private socket. The body goes through stdin and the API key through a file,
// so neither shows up in the hub's process list.
func hubAPI(method, path string, body, reply any) error {
	data, stdin := "", ""
	if body != nil {
		text, err := json.Marshal(body)
		if err != nil {
			return err
		}
		data, stdin = "--data-binary @-", string(text)
	}
	text, err := onHub(fmt.Sprintf(`
set -eu
state="$HOME/.local/state/syncthing"
header=$(mktemp); trap 'rm -f "$header"' EXIT
sed -n 's#.*<apikey>\(.*\)</apikey>.*#X-API-Key: \1#p' "$state/config.xml" > "$header"
curl -sS --fail-with-body -X %s -H "@$header" --unix-socket "$state/gui.sock" %s %s
`, method, data, shellQuote("http://localhost/rest/"+path)), stdin)
	if err != nil {
		return err
	}
	return decode(text, reply)
}

// encryptionPassword returns the one password shared by all encrypted
// repositories, creating it in the macOS Keychain the first time.
func encryptionPassword() (string, error) {
	find := func() (string, error) {
		out, err := exec.Command("security", "find-generic-password", "-s", keychainItem, "-w").Output()
		return strings.TrimSpace(string(out)), err
	}
	password, err := find()
	if err == nil {
		return password, nil
	}
	if exit, ok := errors.AsType[*exec.ExitError](err); !ok || exit.ExitCode() != 44 { // 44 means that the item does not exist
		return "", fmt.Errorf("read %s from the Keychain: %w", keychainItem, err)
	}
	password = rand.Text() + rand.Text()
	// "security -i" reads the command from stdin, which keeps the password out
	// of the process list.
	create := exec.Command("security", "-i")
	create.Stdin = strings.NewReader(fmt.Sprintf("add-generic-password -a repo-sync -s %s -w %s\n", keychainItem, password))
	if err := create.Run(); err != nil {
		return "", fmt.Errorf("store %s in the Keychain: %w", keychainItem, err)
	}
	if stored, err := find(); err != nil || stored != password {
		return "", fmt.Errorf("store %s in the Keychain: it did not read back", keychainItem)
	}
	fmt.Printf("Created an encryption password in the Keychain, named %s.\n", keychainItem)
	return password, nil
}
