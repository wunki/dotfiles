package main

import (
	"bytes"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path"
	"path/filepath"
	"regexp"
	"strings"
)

// These come from the settings file. There are no defaults in the code, so the
// file always shows what is in effect.
var (
	hub         string // ssh host name of the server in the middle
	hubFolder   string // where it keeps repositories, such as "~/code"
	localFolder string // where this computer keeps them, as an absolute path
)

func loadSettings() error {
	file := filepath.Join(os.Getenv("HOME"), ".config", "repo-sync", "config")
	for name, value := range map[string]*string{"hub": &hub, "hubFolder": &hubFolder, "folder": &localFolder} {
		out, err := exec.Command("git", "config", "--file", file, "--get", "repo-sync."+name).Output()
		if exit, ok := errors.AsType[*exec.ExitError](err); ok && len(exit.Stderr) > 0 {
			return fmt.Errorf("read the settings: %s", bytes.TrimSpace(exit.Stderr))
		}
		*value = strings.TrimSpace(string(out))
		if err != nil || *value == "" {
			return fmt.Errorf("%s has no setting %q; \"make repo-sync\" in the dotfiles links this file", file, name)
		}
	}
	if rest, ok := strings.CutPrefix(localFolder, "~/"); ok {
		localFolder = filepath.Join(os.Getenv("HOME"), rest)
	}
	if !filepath.IsAbs(localFolder) {
		return fmt.Errorf("%s: folder is %q, but has to start with ~/ or /", file, localFolder)
	}
	return nil
}

// plainPath matches a path that needs no quoting in a shell command on the hub.
var plainPath = regexp.MustCompile(`^(~/|/)[A-Za-z0-9._/-]+$`)

// placeOnHub returns where the hub keeps a repository: in the place the user
// chose, or else in the same subfolder as here. A repository from outside
// localFolder goes directly into hubFolder.
func placeOnHub(repo, chosen string) (string, error) {
	place := chosen
	if chosen == "" {
		below, err := filepath.Rel(localFolder, repo)
		if err != nil || below == "." || !filepath.IsLocal(below) {
			below = filepath.Base(repo)
		}
		place = path.Join(hubFolder, below)
	} else if below, ok := strings.CutPrefix(chosen, os.Getenv("HOME")+"/"); ok {
		place = "~/" + below // the shell here already replaced "~"
	}
	place = path.Clean(place)
	if !plainPath.MatchString(place) {
		return "", fmt.Errorf("%q can't be a folder on %s; start with ~/ or /, and use letters, digits, dot, dash or underscore in every name", place, hub)
	}
	return place, nil
}

// placeHere returns where this computer keeps a repository from the hub: in the
// place the user chose, or else in the same subfolder as on the hub.
func placeHere(name, onHub, chosen string) (string, error) {
	if chosen != "" {
		return filepath.Abs(chosen)
	}
	// The hub names this place, so make sure that it can't be anywhere else.
	below, ok := strings.CutPrefix(onHub, path.Clean(hubFolder)+"/")
	if !ok || !filepath.IsLocal(below) {
		return "", fmt.Errorf("%s keeps %s in %s, outside %s; say where it goes here: repo-sync join %s PATH", hub, name, onHub, hubFolder, name)
	}
	return filepath.Join(localFolder, below), nil
}
