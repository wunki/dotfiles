package main

import (
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"strings"
	"time"
)

// adminPort is where Tailscale serves Syncthing's admin page. The normal https
// port stays free for websites.
const adminPort = "8384"

type tailscaleName struct {
	Name string // such as "macbook-air"
	Host string // such as "macbook-air.tail1234.ts.net"
	IP   string
}

// device is another computer in Syncthing's config.
type device struct {
	DeviceID  string   `json:"deviceID"`
	Name      string   `json:"name"`
	Addresses []string `json:"addresses"`
	// Syncthing 2.2.0 gives a new folder's password to the first connection
	// only, so an encrypted folder never finishes over several.
	NumConnections int `json:"numConnections"`
}

// setup connects the Syncthing that runs on this computer to the hub over
// Tailscale. Running it again repairs the settings.
func setup() error {
	me, err := tailscaleSelf()
	if err != nil {
		return err
	}
	myID, err := deviceID(localAPI)
	if err != nil {
		return fmt.Errorf(`%w
Install the Syncthing app, open it, let it start at login, and run setup again:
  https://github.com/syncthing/syncthing-macos/releases`, err)
	}
	hubID, err := deviceID(hubAPI)
	if err != nil {
		return fmt.Errorf("%w\nsetup needs \"ssh %s\" to work here without asking for a password, and Syncthing to run on %s", err, hub, hub)
	}
	var hubOptions struct {
		ListenAddresses []string `json:"listenAddresses"`
	}
	if err := hubAPI("GET", "config/options", nil, &hubOptions); err != nil {
		return err
	}
	if len(hubOptions.ListenAddresses) != 1 || !strings.HasPrefix(hubOptions.ListenAddresses[0], "tcp://") {
		return fmt.Errorf("%s should listen on its Tailscale address only, but listens on %v", hub, hubOptions.ListenAddresses)
	}

	address := "tcp://" + me.IP + ":22000"
	for _, change := range []struct {
		path string
		body any
	}{
		{"config/options", map[string]any{ // only Tailscale can reach it, and nothing goes outside
			"listenAddresses":       []string{address},
			"globalAnnounceEnabled": false,
			"localAnnounceEnabled":  false,
			"relaysEnabled":         false,
			"natEnabled":            false,
			"crashReportingEnabled": false,
			"urAccepted":            -1, // no usage reports
		}},
		{"config/defaults/folder", map[string]any{ // seconds to wait before sending and fetching a change
			"fsWatcherDelayS": 0.3,
			"pullerDelayS":    0.1,
		}},
	} {
		if err := localAPI("PATCH", change.path, change.body, nil); err != nil {
			return err
		}
	}
	if err := forgetOldHub(hubID); err != nil {
		return err
	}
	if err := localAPI("POST", "config/devices", device{hubID, hub, hubOptions.ListenAddresses, 1}, nil); err != nil {
		return err
	}
	if err := hubAPI("POST", "config/devices", device{myID, me.Name, []string{address}, 1}, nil); err != nil {
		return err
	}
	if err := waitForHub(); err != nil {
		return err
	}
	fmt.Printf("Connected to %s. Fetch a repository with \"repo-sync join NAME\".\n", hub)
	return serveAdminPage(me)
}

// tailscaleSelf returns how this computer is known on the Tailscale network.
func tailscaleSelf() (tailscaleName, error) {
	cmd := exec.Command(tailscaleCommand(), "status", "--json")
	cmd.Stderr = os.Stderr
	out, err := cmd.Output()
	if err != nil {
		return tailscaleName{}, fmt.Errorf("ask Tailscale for this computer's address: %w", err)
	}
	var status struct {
		Self struct {
			DNSName      string
			TailscaleIPs []string
		}
	}
	if err := json.Unmarshal(out, &status); err != nil {
		return tailscaleName{}, fmt.Errorf("read Tailscale's status: %w", err)
	}
	host := strings.TrimSuffix(status.Self.DNSName, ".")
	if host == "" || len(status.Self.TailscaleIPs) == 0 {
		return tailscaleName{}, errors.New("Tailscale is not connected on this computer")
	}
	name, _, _ := strings.Cut(host, ".")
	return tailscaleName{Name: name, Host: host, IP: status.Self.TailscaleIPs[0]}, nil
}

// tailscaleCommand finds the command line tool, which the Mac app does not put
// on the PATH by itself.
func tailscaleCommand() string {
	const inApp = "/Applications/Tailscale.app/Contents/MacOS/Tailscale"
	if _, err := exec.LookPath("tailscale"); err != nil {
		if _, err := os.Stat(inApp); err == nil {
			return inApp
		}
	}
	return "tailscale"
}

// forgetOldHub removes an earlier hub. A hub that was reinstalled has a new ID,
// and two devices with its name would hide which one is connected.
func forgetOldHub(hubID string) error {
	var devices []device
	if err := localAPI("GET", "config/devices", nil, &devices); err != nil {
		return err
	}
	for _, d := range devices {
		if d.Name == hub && d.DeviceID != hubID {
			if err := localAPI("DELETE", "config/devices/"+d.DeviceID, nil, nil); err != nil {
				return err
			}
		}
	}
	return nil
}

// waitForSyncthing returns once Syncthing answers with its new settings.
func waitForSyncthing() (err error) {
	for range 60 {
		if _, err = deviceID(localAPI); err == nil {
			return nil
		}
		time.Sleep(500 * time.Millisecond)
	}
	return fmt.Errorf("Syncthing does not answer after 30s: %w", err)
}

// waitForHub returns once this computer is connected to the hub.
func waitForHub() error {
	for range 30 {
		_, connected, err := hubConnection()
		if err != nil || connected {
			return err
		}
		time.Sleep(time.Second)
	}
	return fmt.Errorf("%s is not connected after 30s; check that Tailscale is on, and Syncthing on %s", hub, hub)
}

// serveAdminPage makes Syncthing's admin page available to every device on the
// Tailscale network. It has no password, by choice.
func serveAdminPage(me tailscaleName) error {
	config, err := readLocalConfig()
	if err != nil {
		return err
	}
	cmd := exec.Command(tailscaleCommand(), "serve", "--bg", "--yes", "--https="+adminPort, "https+insecure://"+config.Address)
	cmd.Stdout, cmd.Stderr = os.Stdout, os.Stderr // it can show a link to visit first
	if err := cmd.Run(); err != nil {
		return fmt.Errorf("syncing works, but Tailscale does not serve the admin page: %w\nIf access was denied, run this once as an administrator, then run setup again:\n  sudo tailscale set --operator=%s", err, os.Getenv("USER"))
	}
	// Syncthing normally accepts only the name "localhost", so that a website
	// can't point its own name at this page and take control of it. Tailscale
	// uses another name, so that check has to go. https does its job instead:
	// a browser refuses Syncthing's certificate for the website's name.
	if err := localAPI("PATCH", "config/gui", map[string]bool{"useTLS": true, "insecureSkipHostcheck": true}, nil); err != nil {
		return err
	}
	if err := waitForSyncthing(); err != nil {
		return err
	}
	fmt.Printf("Admin page: https://%s:%s (the first visit can take half a minute)\n", me.Host, adminPort)
	return nil
}
