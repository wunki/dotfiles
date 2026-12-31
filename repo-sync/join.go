package main

import (
	"errors"
	"fmt"
	"io/fs"
	"net/url"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"time"
)

// joining is the type of a folder that join is still filling. Syncthing sends
// no file contents from such a folder, so files that appear before the ignore
// rules are complete stay here. If join stops halfway, running it again
// continues.
const joining = "receiveonly"

// join fetches a repository that another computer shares into ~/Code.
func join(name string) error {
	if err := waitForHub(); err != nil {
		return err
	}
	there, err := findManaged(hubAPI, name)
	if err != nil {
		return err
	}
	if there == nil {
		return notShared(name)
	}
	here, err := findManaged(localAPI, name)
	if err != nil {
		return err
	}
	repo := filepath.Join(os.Getenv("HOME"), "Code", name)
	switch {
	case here == nil:
		if err := startJoin(*there, repo); err != nil {
			return err
		}
	case here.Type != joining:
		return fmt.Errorf("%s already syncs here, in %s", name, here.Path)
	default:
		repo = here.Path
		if _, err := os.Stat(filepath.Join(repo, ".stignore")); err != nil {
			return startOver(name, "files of the unfinished join are gone")
		}
	}

	if err := receiveEverything(name, repo); err != nil {
		if errors.Is(err, errWrongPassword) {
			return errors.Join(err, undoJoin(name, repo))
		}
		return err
	}
	if err := localAPI("PATCH", "config/folders/"+url.PathEscape(name), map[string]string{"type": "sendreceive"}, nil); err != nil {
		return err
	}
	// A .gitignore that changed since the rules were written went unnoticed,
	// because watch leaves a joining folder alone.
	if err := refreshFolder(folder{ID: name, Path: repo}); err != nil {
		return err
	}
	fmt.Printf("%s now syncs here, in %s.\n", name, repo)
	fmt.Println("What git ignores did not come along, such as .env files and installed packages.")
	return nil
}

// errWrongPassword needs the join undone at once: until then Syncthing drops the
// whole connection to the hub, and no other repository syncs either.
var errWrongPassword = fmt.Errorf(`this computer has another password than the one that encrypted the repository. Compare them, by running this on both:
  security find-generic-password -s %[1]s -w
Delete the wrong one and join again to enter the right one:
  security delete-generic-password -s %[1]s`, keychainItem)

// startOver explains the way out when running join again can't help.
func startOver(name, reason string) error {
	return fmt.Errorf("%s: %s. Run \"repo-sync remove %s\", move ~/Code/%s away if it is still there, and join again", name, reason, name, name)
}

func undoJoin(name, repo string) error {
	if err := unshare(name); err != nil {
		return err
	}
	if err := os.Remove(filepath.Join(repo, ".stignore")); err != nil {
		return err
	}
	return os.Remove(repo) // fails, and so deletes nothing, when files are left
}

func notShared(name string) error {
	folders, err := managedFolders(hubAPI)
	if err != nil {
		return err
	}
	var names []string
	for _, f := range folders {
		names = append(names, f.ID)
	}
	return fmt.Errorf("%s has no repository named %s; it has: %s", hub, name, strings.Join(names, ", "))
}

// startJoin adds the folder to Syncthing on the hub and here.
func startJoin(there folder, repo string) error {
	// Syncthing would merge these files into the repository on every computer.
	entries, err := os.ReadDir(repo)
	if err != nil && !errors.Is(err, fs.ErrNotExist) {
		return err
	}
	// A join that failed earlier can leave .stignore behind.
	if slices.ContainsFunc(entries, func(e fs.DirEntry) bool { return e.Name() != ".stignore" }) {
		return fmt.Errorf("%s already has files in it; move it away first", repo)
	}
	me, err := deviceID(localAPI)
	if err != nil {
		return err
	}
	hubID, err := deviceID(hubAPI)
	if err != nil {
		return err
	}
	password := ""
	if there.Type == encryptedType {
		if password, err = encryptionPassword(); err != nil {
			return err
		}
	}
	if err := saveGlobalRules(); err != nil {
		return err
	}
	if err := os.MkdirAll(repo, 0o755); err != nil {
		return err
	}
	// Git's rules are still on the hub, so start with the fixed ones.
	starter := strings.Join(append([]string{stignoreHeader}, gitDirRules...), "\n") + "\n"
	if err := os.WriteFile(filepath.Join(repo, ".stignore"), []byte(starter), 0o644); err != nil {
		return err
	}

	path := "config/folders/" + url.PathEscape(there.ID)
	others := slices.DeleteFunc(slices.Clone(there.Devices), func(d folderDevice) bool { return d.DeviceID == me })
	withMe := append(slices.Clone(others), folderDevice{DeviceID: me})
	if err := hubAPI("PATCH", path, map[string][]folderDevice{"devices": withMe}, nil); err != nil {
		return err
	}
	if err := localAPI("POST", "config/folders", folder{
		ID: there.ID, Label: there.ID + managedLabel, Path: repo, Type: joining, MarkerName: ".stignore",
		Devices: []folderDevice{{DeviceID: me}, {DeviceID: hubID, EncryptionPassword: password}},
	}, nil); err != nil {
		if undo := hubAPI("PATCH", path, map[string][]folderDevice{"devices": others}, nil); undo != nil {
			err = fmt.Errorf("%w; and %s still shares it with this computer: %w", err, hub, undo)
		}
		return err
	}
	return nil
}

// receiveEverything returns when the repository is complete and has its rules.
func receiveEverything(name, repo string) error {
	if err := waitUntilReceived(name); err != nil {
		return err
	}
	if _, err := writeStignore(repo); err != nil {
		return err
	}
	// Syncthing has to apply the rules before the folder may send anything.
	return localAPI("POST", "db/scan?folder="+url.QueryEscape(name), nil, nil)
}

// waitUntilReceived returns when nothing is missing from the folder. It gives
// up when nothing arrives for a minute.
func waitUntilReceived(name string) error {
	const patience = time.Minute
	me, err := deviceID(localAPI)
	if err != nil {
		return err
	}
	start := time.Now()
	last, lastChange, lastReport := missing{}, start, start
	for {
		need, err := stillMissing(name, me)
		if err != nil {
			return err
		}
		if need.Items == 0 && !need.Busy {
			return nil
		}
		if err := passwordRefused(start); err != nil {
			return err
		}
		if need != last || need.Busy {
			last, lastChange = need, time.Now()
		}
		if time.Since(lastChange) > patience {
			if need.Changed > 0 {
				return startOver(name, "files were changed here before the join was finished")
			}
			return fmt.Errorf("nothing arrived for %s in %s, and %d items are missing; check \"repo-sync status\", then run \"repo-sync join %s\" again to continue", name, patience, need.Items, name)
		}
		if time.Since(lastReport) > 5*time.Second {
			lastReport = time.Now()
			fmt.Printf("%s: %d items to go\n", name, need.Items)
		}
		time.Sleep(500 * time.Millisecond)
	}
}

type missing struct {
	Items int
	Bytes int
	Busy  bool // Syncthing is working on it, which can take long for one large file
	// Changed counts files that were changed here too early. The hub's version
	// of such a file can't arrive any more.
	Changed int
}

// stillMissing reports what the folder lacks. The hub has to agree, because the
// count here can be zero before the hub has listed all of its files.
func stillMissing(name, me string) (missing, error) {
	var here folderState
	if err := localAPI("GET", "db/status?folder="+url.QueryEscape(name), nil, &here); err != nil {
		return missing{}, err
	}
	if here.Error != "" {
		return missing{}, fmt.Errorf("Syncthing can't sync %s: %s", name, here.Error)
	}
	if here.State != "idle" || here.NeedItems > 0 {
		return missing{Items: here.NeedItems, Bytes: here.NeedBytes, Busy: here.State != "idle"}, nil
	}
	if here.GlobalFiles == 0 {
		return missing{Items: 1}, nil // the hub has not listed its files yet
	}
	var there struct {
		NeedItems   int `json:"needItems"`
		NeedDeletes int `json:"needDeletes"`
		NeedBytes   int `json:"needBytes"`
	}
	if err := hubAPI("GET", "db/completion?folder="+url.QueryEscape(name)+"&device="+me, nil, &there); err != nil {
		return missing{}, err
	}
	return missing{Items: there.NeedItems + there.NeedDeletes, Bytes: there.NeedBytes, Changed: here.ChangedHere}, nil
}

// passwordRefused returns errWrongPassword when Syncthing lost a connection
// over it after since. Syncthing reports that nowhere but in its events.
func passwordRefused(since time.Time) error {
	var events []struct {
		Time time.Time `json:"time"`
		Data struct {
			Error string `json:"error"`
		} `json:"data"`
	}
	if err := localAPI("GET", "events?since=0&timeout=1&events=DeviceDisconnected", nil, &events); err != nil {
		return err
	}
	for _, e := range events {
		if e.Time.After(since) && strings.Contains(e.Data.Error, "different encryption passwords") {
			return errWrongPassword
		}
	}
	return nil
}
