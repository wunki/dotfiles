package main

import (
	"errors"
	"fmt"
	"io/fs"
	"net/url"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"time"
)

// onlyPlain matches what needs no quoting in a shell command on the hub.
var onlyPlain = regexp.MustCompile(`^[A-Za-z0-9._/-]+$`)

func add(dir string) error {
	repo, err := filepath.Abs(dir)
	if err != nil {
		return err
	}
	name, place := filepath.Base(repo), placeBelowCode(repo)

	// Check both sides before changing anything.
	if err := waitForHub(); err != nil {
		return err
	}
	if err := checkRepository(repo, place); err != nil {
		return err
	}
	if err := checkNameIsFree(name, place); err != nil {
		return err
	}
	if err := saveGlobalRules(); err != nil {
		return err
	}
	if err := configureGit(repo); err != nil {
		return err
	}
	// The rules must exist before Syncthing knows the folder, or it sends
	// ignored files too.
	if _, err := writeStignore(repo); err != nil {
		return err
	}
	if err := share(repo, name, place); err != nil {
		return err
	}
	fmt.Printf("%s now syncs with %s.\n", name, hub)
	return reportEnvFiles(repo)
}

// placeBelowCode returns the place of a repository below ~/Code, such as
// "bitebottom/site". It is the same on every computer, and below hubCode on the
// hub. A repository from outside ~/Code goes directly into it.
func placeBelowCode(repo string) string {
	place, err := filepath.Rel(filepath.Join(os.Getenv("HOME"), "Code"), repo)
	if err != nil || place == "." || !filepath.IsLocal(place) {
		return filepath.Base(repo)
	}
	return place
}

// checkRepository refuses what repo-sync can't share safely.
func checkRepository(repo, place string) error {
	if info, err := os.Stat(filepath.Join(repo, ".git")); err != nil || !info.IsDir() {
		return fmt.Errorf("%s is not the root of a git repository (linked worktrees can't sync)", repo)
	}
	if !onlyPlain.MatchString(place) {
		return fmt.Errorf("%q can't be a folder on %s; use letters, digits, dot, dash or underscore in every name", place, hub)
	}
	_, nested, err := wantedFiles(repo)
	if err != nil {
		return err
	}
	if len(nested) > 0 {
		return fmt.Errorf("%s contains other repositories or submodules, which repo-sync can't sync: %s", repo, strings.Join(nested, ", "))
	}
	return nil
}

func checkNameIsFree(name, place string) error {
	for _, side := range []struct {
		where string
		call  api
	}{{"this computer", localAPI}, {hub, hubAPI}} {
		var folders []folder
		if err := side.call("GET", "config/folders", nil, &folders); err != nil {
			return err
		}
		if slices.ContainsFunc(folders, func(f folder) bool { return f.ID == name }) {
			return fmt.Errorf(`Syncthing on %s already has a folder named %s
If another computer shares it, run "repo-sync join %s" to get it here.
If an earlier add stopped halfway, run "repo-sync remove %s" and try again`, side.where, name, name, name)
		}
	}
	existing, err := onHub("ls -A "+hubCode+place+" 2>/dev/null || true", "")
	if err != nil {
		return err
	}
	if len(existing) > 0 {
		return fmt.Errorf("%s on %s already has files in it; move or delete them there first", hubCode+place, hub)
	}
	return nil
}

// share adds the folder to Syncthing here and then on the hub. The hub gets it
// only after the first scan here is done. Until then another computer could
// join, and would take the half-scanned repository for the whole one.
func share(repo, name, place string) error {
	me, err := deviceID(localAPI)
	if err != nil {
		return err
	}
	hubID, err := deviceID(hubAPI)
	if err != nil {
		return err
	}
	// With .stignore as the marker, Syncthing stops the moment the rules are
	// gone, for example after "git clean -x". Otherwise it would send everything.
	shared := folder{
		ID: name, Label: name + managedLabel, Path: repo, MarkerName: ".stignore",
		Devices: []folderDevice{{DeviceID: me}, {DeviceID: hubID}},
	}
	if err := localAPI("POST", "config/folders", shared, nil); err != nil {
		return err
	}
	fmt.Printf("Reading %s...\n", name)
	err = waitUntilStarted(name)
	if err == nil {
		err = localAPI("POST", "db/scan?folder="+url.QueryEscape(name), nil, nil)
	}
	if err == nil {
		shared.Path, shared.MarkerName = hubCode+place, "" // no .stignore there
		err = hubAPI("POST", "config/folders", shared, nil)
	}
	if err != nil {
		return errors.Join(err, localAPI("DELETE", "config/folders/"+url.PathEscape(name), nil, nil))
	}
	return nil
}

// waitUntilStarted returns once Syncthing works on the folder, or its error.
func waitUntilStarted(id string) error {
	for range 20 {
		var state folderState
		if err := localAPI("GET", "db/status?folder="+url.QueryEscape(id), nil, &state); err != nil {
			return err
		}
		if state.Error != "" {
			return fmt.Errorf("Syncthing can't sync %s: %s", id, state.Error)
		}
		if state.State != "" {
			return nil
		}
		time.Sleep(250 * time.Millisecond)
	}
	return fmt.Errorf("Syncthing has not started on %s after 5s; see \"repo-sync status\"", id)
}

// configureGit changes the repository's own git settings so that git on two
// computers can share one .git.
func configureGit(repo string) error {
	// Git notes inode numbers and similar details in .git/index, and rewrites
	// the file when they differ, which they always do on another computer. Two
	// computers running "git status" would then fight over it. These settings
	// make git compare only size and modification time, which Syncthing keeps.
	//
	// Other computers don't get .git/worktrees, so their cleanup would see the
	// commits of a linked worktree as unused, and delete them here too.
	settings := map[string]string{"core.checkStat": "minimal", "core.trustctime": "false", "gc.pruneExpire": "never"}
	for key, value := range settings {
		if _, err := git(repo, "config", key, value); err != nil {
			return err
		}
	}

	// .git/info/exclude syncs too, so this also hides what Syncthing keeps in
	// the copy on the hub.
	exclude := filepath.Join(repo, ".git", "info", "exclude")
	current, err := os.ReadFile(exclude)
	if err != nil && !errors.Is(err, fs.ErrNotExist) {
		return err
	}
	text := string(current)
	if text != "" && !strings.HasSuffix(text, "\n") {
		text += "\n"
	}
	for _, name := range []string{"/.stignore", "/.stfolder", "/.stversions"} {
		if !strings.Contains("\n"+text, "\n"+name+"\n") {
			text += name + "\n"
		}
	}
	if text == string(current) {
		return nil
	}
	if err := os.MkdirAll(filepath.Dir(exclude), 0o755); err != nil {
		return err
	}
	return os.WriteFile(exclude, []byte(text), 0o644)
}

// reportEnvFiles names the .env files that stay behind, because the
// repository won't run on the next computer without them.
func reportEnvFiles(repo string) error {
	ignored, err := ignoredPaths(repo)
	if err != nil {
		return err
	}
	env := slices.DeleteFunc(ignored, func(f string) bool { return !strings.HasPrefix(filepath.Base(f), ".env") })
	if len(env) > 0 {
		fmt.Println("Not synced, because git ignores them:", strings.Join(env, ", "))
	}
	return nil
}

func remove(name string) error {
	if err := unshare(name); err != nil {
		return err
	}
	fmt.Printf("%s no longer syncs. Its files on %s are still there, and here too.\n", name, hub)
	return nil
}

// unshare takes this computer out of a shared folder. The hub drops the folder
// when no other computer uses it. The hub goes first, so that a failure there
// leaves the local folder in place and remove can run again.
func unshare(name string) error {
	me, err := deviceID(localAPI)
	if err != nil {
		return err
	}
	there, err := findManaged(hubAPI, name)
	if err != nil {
		return err
	}
	here, err := findManaged(localAPI, name)
	if err != nil {
		return err
	}
	if there == nil && here == nil {
		return fmt.Errorf("%s is not a repository that repo-sync added", name)
	}
	path := "config/folders/" + url.PathEscape(name)
	if there != nil {
		others := slices.DeleteFunc(there.Devices, func(d folderDevice) bool { return d.DeviceID == me })
		if len(others) > 1 { // the hub itself and another computer
			err = hubAPI("PATCH", path, map[string][]folderDevice{"devices": others}, nil)
		} else {
			err = hubAPI("DELETE", path, nil, nil)
		}
		if err != nil {
			return err
		}
	}
	if here != nil {
		if err := localAPI("DELETE", path, nil, nil); err != nil {
			return err
		}
	}
	return nil
}
