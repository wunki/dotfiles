package main

import (
	"bytes"
	"crypto/rand"
	"crypto/tls"
	"crypto/x509"
	"encoding/json"
	"encoding/pem"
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

// managedLabel ends the label of every folder that repo-sync added. Nothing
// inside the repository could mark it: "git clean -x" deletes it.
const managedLabel = " (repo-sync)"

// encryptedType makes the hub store a folder without being able to read it.
const encryptedType = "receiveencrypted"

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
	return slices.DeleteFunc(folders, func(f folder) bool { return !strings.HasSuffix(f.Label, managedLabel) }), nil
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
	Address string
	APIKey  string
	Cert    []byte // Syncthing's own certificate when the API needs https, else empty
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
		var parsed struct {
			GUI struct {
				TLS     bool   `xml:"tls,attr"`
				Address string `xml:"address"`
				APIKey  string `xml:"apikey"`
			} `xml:"gui"`
		}
		if err := xml.Unmarshal(text, &parsed); err != nil {
			return localConfig{}, fmt.Errorf("read %s: %w", file, err)
		}
		config := localConfig{Address: parsed.GUI.Address, APIKey: parsed.GUI.APIKey}
		if parsed.GUI.TLS {
			config.Cert, err = os.ReadFile(filepath.Join(home, dir, "https-cert.pem"))
		}
		return config, err
	}
	return localConfig{}, errors.New("Syncthing has not run on this computer yet; see \"repo-sync setup\"")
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
	client := http.Client{Timeout: 10 * time.Minute} // a scan answers when it is done
	scheme := "http://"
	if config.Cert != nil {
		scheme = "https://"
		if client.Transport, err = trustOnly(config.Cert); err != nil {
			return err
		}
		defer client.CloseIdleConnections()
	}
	request, err := http.NewRequest(method, scheme+config.Address+"/rest/"+path, payload)
	if err != nil {
		return err
	}
	request.Header.Set("X-API-Key", config.APIKey)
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

// trustOnly accepts one self-signed certificate, whatever name it carries, so
// that only the real Syncthing gets the API key.
func trustOnly(certificate []byte) (*http.Transport, error) {
	block, _ := pem.Decode(certificate)
	if block == nil {
		return nil, errors.New("Syncthing's https-cert.pem holds no certificate")
	}
	parsed, err := x509.ParseCertificate(block.Bytes)
	if err != nil {
		return nil, fmt.Errorf("read Syncthing's https-cert.pem: %w", err)
	}
	if len(parsed.DNSNames) == 0 {
		return nil, errors.New("Syncthing's https-cert.pem names no computer")
	}
	pool := x509.NewCertPool()
	pool.AddCert(parsed)
	return &http.Transport{TLSClientConfig: &tls.Config{RootCAs: pool, ServerName: parsed.DNSNames[0]}}, nil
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
// repositories. The first computer creates it in the macOS Keychain, and every
// other one asks for it.
func encryptionPassword() (string, error) {
	password, err := keychainPassword()
	if password != "" || err != nil {
		return password, err
	}
	exists, err := passwordExists()
	if err != nil {
		return "", err
	}
	// Either way, security gets the password through stdin, which keeps it out
	// of the process list.
	var create *exec.Cmd
	if exists {
		fmt.Printf(`This computer needs the encryption password. On a computer that has it, run:
  security find-generic-password -s %s -w
and paste the result here, twice. If no computer has one, enter a new long password.
`, keychainItem)
		create = exec.Command("security", "add-generic-password", "-a", "repo-sync", "-s", keychainItem, "-w")
		create.Stdin, create.Stdout = os.Stdin, os.Stdout
	} else {
		create = exec.Command("security", "-i")
		create.Stdin = strings.NewReader(fmt.Sprintf("add-generic-password -a repo-sync -s %s -w %s\n", keychainItem, rand.Text()+rand.Text()))
	}
	create.Stderr = os.Stderr
	if err := create.Run(); err != nil {
		return "", fmt.Errorf("store %s in the Keychain: %w", keychainItem, err)
	}
	password, err = keychainPassword()
	if err == nil && password == "" {
		err = fmt.Errorf("store %s in the Keychain: it is not there afterwards", keychainItem)
	}
	if err == nil && !exists {
		fmt.Printf("Created an encryption password in the Keychain, named %s.\n", keychainItem)
	}
	return password, err
}

// keychainPassword returns "" when the Keychain has no password yet. A stored
// empty password is an error, because Syncthing takes it for "don't encrypt".
func keychainPassword() (string, error) {
	cmd := exec.Command("security", "find-generic-password", "-s", keychainItem, "-w")
	var stderr bytes.Buffer
	cmd.Stderr = &stderr
	out, err := cmd.Output()
	if exit, ok := errors.AsType[*exec.ExitError](err); ok && exit.ExitCode() == 44 { // no such item
		return "", nil
	}
	if err != nil {
		return "", fmt.Errorf("read %s from the Keychain: %w: %s", keychainItem, err, bytes.TrimSpace(stderr.Bytes()))
	}
	password := strings.TrimSpace(string(out))
	if password == "" {
		return "", fmt.Errorf("the password %[1]s in the Keychain is empty; delete it with \"security delete-generic-password -s %[1]s\" and try again", keychainItem)
	}
	return password, nil
}

// passwordExists reports whether another computer may already have the
// password: one is set up besides this one and the hub, or the hub stores an
// encrypted repository.
func passwordExists() (bool, error) {
	var devices []device
	if err := hubAPI("GET", "config/devices", nil, &devices); err != nil {
		return false, err
	}
	folders, err := managedFolders(hubAPI)
	if err != nil {
		return false, err
	}
	return len(devices) > 2 || slices.ContainsFunc(folders, func(f folder) bool { return f.Type == encryptedType }), nil
}
