package main

import (
	"errors"
	"fmt"
	"io/fs"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
)

func gitCommand(repo string, args ...string) *exec.Cmd {
	cmd := exec.Command("git", append([]string{"-C", repo}, args...)...)
	cmd.Env = append(os.Environ(), "GIT_CONFIG_GLOBAL="+statePath("gitconfig"))
	return cmd
}

func statePath(name string) string {
	return filepath.Join(os.Getenv("HOME"), ".local", "state", "repo-sync", name)
}

// saveGlobalRules copies the user's global ignore list to a place the
// background job can read. ~/.gitconfig and ~/.gitignore can be links into
// iCloud Drive, which macOS hides from background jobs, so every git call here
// uses the copy. Only commands the user runs in a terminal refresh it.
func saveGlobalRules() error {
	out, err := exec.Command("git", "config", "--global", "--type=path", "--default", "", "core.excludesfile").Output()
	if err != nil {
		return fmt.Errorf("read core.excludesfile from the global git config: %w", err)
	}
	file := strings.TrimSpace(string(out))
	isDefault := file == ""
	if isDefault {
		config := os.Getenv("XDG_CONFIG_HOME")
		if config == "" {
			config = filepath.Join(os.Getenv("HOME"), ".config")
		}
		file = filepath.Join(config, "git", "ignore") // git's default
	}
	rules, err := os.ReadFile(file)
	if err != nil && !(isDefault && errors.Is(err, fs.ErrNotExist)) {
		return fmt.Errorf("read the global gitignore: %w", err)
	}
	if err := os.MkdirAll(statePath(""), 0o755); err != nil {
		return err
	}
	if err := os.WriteFile(statePath("ignore"), rules, 0o644); err != nil {
		return err
	}
	config := fmt.Sprintf("[core]\n\texcludesfile = %q\n", statePath("ignore"))
	return os.WriteFile(statePath("gitconfig"), []byte(config), 0o644)
}

func git(repo string, args ...string) (string, error) {
	out, err := gitCommand(repo, args...).Output()
	if err != nil {
		if exit, ok := errors.AsType[*exec.ExitError](err); ok {
			return "", fmt.Errorf("git %s in %s: %w: %s", args[0], repo, err, strings.TrimSpace(string(exit.Stderr)))
		}
		return "", fmt.Errorf("git %s in %s: %w", args[0], repo, err)
	}
	return string(out), nil
}

// gitList runs a git command that prints entries separated by NUL.
func gitList(repo string, args ...string) ([]string, error) {
	out, err := git(repo, args...)
	return strings.FieldsFunc(out, func(r rune) bool { return r == 0 }), err
}

// wantedFiles returns the files git tracks or would add, and separately the
// other repositories inside this one. Git does not look into those.
func wantedFiles(repo string) (files, nested []string, err error) {
	// During a merge conflict git lists a file once per version, hence
	// --deduplicate.
	entries, err := gitList(repo, "ls-files", "-z", "-co", "--exclude-standard", "--deduplicate")
	if err != nil {
		return nil, nil, err
	}
	for _, entry := range entries {
		if info, err := os.Lstat(filepath.Join(repo, entry)); err == nil && info.IsDir() {
			nested = append(nested, strings.TrimSuffix(entry, "/"))
		} else {
			files = append(files, entry)
		}
	}
	return files, nested, nil
}

// ignoredPaths returns the files and whole directories that git ignores now.
//
// "matching" names a directory only when a rule ignores the directory itself.
// "ls-files --directory" also names one that merely holds nothing but ignored
// files, and a new file in there may be wanted.
//
// Without --no-optional-locks, status rewrites .git/index, and that change
// would make watch start over.
func ignoredPaths(repo string) ([]string, error) {
	entries, err := gitList(repo, "--no-optional-locks", "status", "--porcelain", "-z", "--no-renames",
		"--untracked-files=all", "--ignored=matching")
	if err != nil {
		return nil, err
	}
	var paths []string
	for _, entry := range entries {
		if p, ignored := strings.CutPrefix(entry, "!! "); ignored {
			paths = append(paths, strings.TrimSuffix(p, "/"))
		}
	}
	return paths, nil
}
