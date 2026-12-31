package main

import (
	"errors"
	"fmt"
	"net/url"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"golang.org/x/text/unicode/norm"
)

type folderState struct {
	State string `json:"state"`
	Error string `json:"error"`
}

type treeEntry struct {
	Name     string      `json:"name"`
	Type     string      `json:"type"`
	Children []treeEntry `json:"children"`
}

// syncedFiles lists every file Syncthing tracks in a folder.
func syncedFiles(id string) (map[string]bool, error) {
	var tree []treeEntry
	if err := localAPI("GET", "db/browse?folder="+url.QueryEscape(id), nil, &tree); err != nil {
		return nil, err
	}
	files := map[string]bool{}
	var walk func(entries []treeEntry, prefix string)
	walk = func(entries []treeEntry, prefix string) {
		for _, e := range entries {
			if e.Type == "FILE_INFO_TYPE_DIRECTORY" {
				walk(e.Children, prefix+e.Name+"/")
			} else {
				files[norm.NFC.String(prefix+e.Name)] = true
			}
		}
	}
	walk(tree, "")
	return files, nil
}

func status() error {
	var devices []struct {
		DeviceID string `json:"deviceID"`
		Name     string `json:"name"`
	}
	if err := localAPI("GET", "config/devices", nil, &devices); err != nil {
		return err
	}
	hubID := ""
	for _, d := range devices {
		if d.Name == hub {
			hubID = d.DeviceID
		}
	}
	if hubID == "" {
		return fmt.Errorf("Syncthing on this computer does not know a device named %s", hub)
	}
	var connections struct {
		Connections map[string]struct {
			Connected bool `json:"connected"`
		} `json:"connections"`
	}
	if err := localAPI("GET", "system/connections", nil, &connections); err != nil {
		return err
	}
	if connections.Connections[hubID].Connected {
		fmt.Println(hub + ": connected")
	} else {
		fmt.Println(hub + ": NOT CONNECTED")
	}

	folders, err := managedFolders(localAPI)
	if err != nil {
		return err
	}
	var failures []error
	for _, f := range folders {
		if err := folderStatus(f, hubID); err != nil {
			failures = append(failures, fmt.Errorf("status of %s: %w", f.ID, err))
		}
	}
	return errors.Join(failures...)
}

func folderStatus(f folder, hubID string) error {
	query := "?folder=" + url.QueryEscape(f.ID)
	var state folderState
	if err := localAPI("GET", "db/status"+query, nil, &state); err != nil {
		return err
	}
	var remote struct {
		Completion float64 `json:"completion"`
	}
	if err := localAPI("GET", "db/completion"+query+"&device="+hubID, nil, &remote); err != nil {
		return err
	}
	// Rounded down, so 100% always means that nothing is left to send.
	fmt.Printf("%s: %s, %s has %d%%\n", f.ID, state.State, hub, int(remote.Completion))
	if state.Error != "" {
		fmt.Println("  error:", state.Error)
	}

	encrypt, err := hasEncryptedOwner(f.Path)
	if err != nil {
		return err
	}
	if encrypt && !f.encrypted() && !strings.HasSuffix(f.Label, plainLabel) {
		fmt.Printf("  %s can read it, but it has a %s remote; remove it, delete it there and add it again\n", hub, encryptedOwner)
	}
	wanted, nested, err := wantedFiles(f.Path)
	if err != nil {
		return err
	}
	for _, dir := range nested {
		fmt.Println("  another repository inside, not synced:", dir)
	}
	synced, err := syncedFiles(f.ID)
	if err != nil {
		return err
	}
	wanted = slices.DeleteFunc(wanted, func(file string) bool {
		_, err := os.Lstat(filepath.Join(f.Path, file))
		return err != nil // deleted, but git still tracks it
	})
	problems := compareFiles(wanted, synced)
	const most = 10
	for _, problem := range problems[:min(len(problems), most)] {
		fmt.Println("  " + problem)
	}
	if len(problems) > most {
		fmt.Printf("  and %d more\n", len(problems)-most)
	}
	return nil
}

// compareFiles describes where Syncthing's files differ from what git wants.
func compareFiles(wanted []string, synced map[string]bool) []string {
	var problems []string
	inGit := map[string]bool{}
	for _, file := range wanted {
		// macOS and Syncthing can spell accented letters with different bytes.
		file = norm.NFC.String(file)
		inGit[file] = true
		if !synced[file] {
			problems = append(problems, "git wants it, Syncthing skips it: "+file)
		}
	}
	for file := range synced {
		switch {
		case strings.Contains(file, ".sync-conflict-"):
			problems = append(problems, "conflict copy: "+file)
		case !strings.HasPrefix(file, ".git/") && !inGit[file]:
			problems = append(problems, "git ignores it, Syncthing sends it: "+file)
		}
	}
	slices.Sort(problems)
	return problems
}
