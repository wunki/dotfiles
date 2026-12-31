package main

import (
	"errors"
	"fmt"
	"io/fs"
	"net/url"
	"os"
	"path/filepath"
	"strings"
	"time"
)

// refresh rebuilds the rules of the folders that needed picks. One broken
// repository does not stop the others.
func refresh(needed func(folder) bool) error {
	folders, err := managedFolders(localAPI)
	if err != nil {
		return err
	}
	var failures []error
	for _, f := range folders {
		if f.Type == joining || !needed(f) {
			continue // join writes the rules once it has all of them
		}
		if err := refreshFolder(f); err != nil {
			failures = append(failures, fmt.Errorf("refresh %s: %w", f.ID, err))
		}
	}
	return errors.Join(failures...)
}

func everyFolder(folder) bool { return true }

func refreshFolder(f folder) error {
	changed, err := writeStignore(f.Path)
	if err != nil || !changed {
		return err
	}
	fmt.Printf("%s: ignore rules updated\n", f.ID)
	// This also starts a folder again that stopped because .stignore was gone.
	return localAPI("POST", "db/scan?folder="+url.QueryEscape(f.ID), nil, nil)
}

// lostRules reports whether something deleted .stignore, such as "git clean -x".
// When .git is gone too, the repository was moved or deleted, and Syncthing must
// stay stopped.
func lostRules(f folder) bool {
	missing := func(name string) bool {
		_, err := os.Stat(filepath.Join(f.Path, name))
		return errors.Is(err, fs.ErrNotExist)
	}
	return !missing(".git") && missing(".stignore")
}

type diskEvent struct {
	ID   int `json:"id"`
	Data struct {
		Folder string `json:"folder"`
		Path   string `json:"path"`
	} `json:"data"`
}

// changesIgnoreRules includes .git/index because committing an ignored file,
// or removing one, changes which files need an exception. A path that ends in
// /.git/HEAD or /.git is another repository that appeared inside this one.
func changesIgnoreRules(path string) bool {
	return path == ".git/index" || path == ".git/info/exclude" || filepath.Base(path) == ".gitignore" ||
		strings.HasSuffix(path, "/.git/HEAD") || strings.HasSuffix(path, "/.git")
}

// watch rebuilds ignore rules whenever Syncthing reports a change to them,
// made here or on another computer.
func watch() error {
	for {
		err := followEvents()
		fmt.Fprintf(os.Stderr, "repo-sync: %s watch restarts in 5s: %v\n", time.Now().Format(time.DateTime), err)
		time.Sleep(5 * time.Second)
	}
}

func followEvents() error {
	var latest []diskEvent
	if err := localAPI("GET", "events/disk?since=0&limit=1&timeout=1", nil, &latest); err != nil {
		return err
	}
	since := 0
	if len(latest) > 0 {
		since = latest[len(latest)-1].ID
	}
	var lastFull time.Time
	changed := map[string]bool{}
	for {
		// A full rebuild at the start catches changes made while nothing was
		// watching. Later ones pick up newly ignored paths that raise no event.
		full := time.Since(lastFull) > 5*time.Minute
		if full {
			lastFull = time.Now()
		}
		logFailure(refresh(func(f folder) bool { return full || changed[f.ID] || lostRules(f) }))
		clear(changed)
		// Syncthing answers as soon as something changes. The short timeout is for
		// lostRules: a deleted .stignore raises no event.
		var events []diskEvent
		if err := localAPI("GET", fmt.Sprintf("events/disk?since=%d&timeout=3", since), nil, &events); err != nil {
			return err // Syncthing restarted, so its event numbers start over
		}
		if len(events) > 0 && events[0].ID != since+1 {
			lastFull = time.Time{} // Syncthing keeps 1000 events, and some are gone
		}
		for _, e := range events {
			since = e.ID
			if changesIgnoreRules(e.Data.Path) {
				changed[e.Data.Folder] = true
			}
		}
	}
}

func logFailure(err error) {
	if err != nil {
		fmt.Fprintf(os.Stderr, "repo-sync: %s %v\n", time.Now().Format(time.DateTime), err)
	}
}
