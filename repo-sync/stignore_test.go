package main

import (
	"io/fs"
	"maps"
	"os"
	"path"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"golang.org/x/text/unicode/norm"
)

// newRepo makes a git repository with these files. Files in tracked are
// committed to the index even when they are ignored.
func newRepo(t *testing.T, files map[string]string, tracked ...string) string {
	t.Helper()
	repo := t.TempDir()
	for name, text := range files {
		file := filepath.Join(repo, name)
		if err := os.MkdirAll(filepath.Dir(file), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(file, []byte(text), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	commands := [][]string{{"init", "-q"}}
	if len(tracked) > 0 {
		commands = append(commands, append([]string{"add", "-f", "--"}, tracked...))
	}
	for _, args := range commands {
		if _, err := git(repo, args...); err != nil {
			t.Fatal(err)
		}
	}
	return repo
}

func rulesFor(t *testing.T, repo string) *matcher {
	t.Helper()
	text, err := buildStignore(repo)
	if err != nil {
		t.Fatal(err)
	}
	m, err := newMatcher(strings.Split(strings.TrimSpace(text), "\n"))
	if err != nil {
		t.Fatal(err)
	}
	return m
}

// An ignored file that syncs can be a leaked secret, and a listed file that
// doesn't is silently missing on the next computer. Git is the judge.
func TestSyncthingSendsWhatGitLists(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	if err := saveGlobalRules(); err != nil {
		t.Fatal(err)
	}
	for name, c := range map[string]struct {
		files   map[string]string
		tracked []string
	}{
		"folder that ignores itself": {files: map[string]string{"secrets/.gitignore": "*", "secrets/prod.key": "", "a": ""}},
		"re-included folder":         {files: map[string]string{".gitignore": ".*\n!.github/\n!.gitignore", ".github/.env": "", ".github/ci.yml": ""}},
		"allowlist":                  {files: map[string]string{".gitignore": "*\n!*/\n!*.go\n!.gitignore", ".env": "", "sub/key.pem": "", "sub/a.go": ""}},
		"committed in ignored folder": {
			files:   map[string]string{".gitignore": "build/", "build/kept": "", "build/junk": ""},
			tracked: []string{"build/kept"},
		},
		"file named like an ignored folder": {
			files:   map[string]string{".gitignore": "build/", "tools/build": "", "build/junk": ""},
			tracked: []string{"tools/build"},
		},
		"nested rules":           {files: map[string]string{"app/.gitignore": "/gen\n*.tmp\n!keep.tmp", "app/gen/x": "", "gen/x": "", "app/b/a.tmp": "", "app/b/keep.tmp": "", "a.tmp": ""}},
		"byte order mark":        {files: map[string]string{".gitignore": "\ufeff.env", ".env": ""}},
		"escaped exclamation":    {files: map[string]string{".gitignore": `\!x`, "!x": "", "x": ""}},
		"escaped end space":      {files: map[string]string{".gitignore": `foo\ `, "foo ": "", "foo": ""}},
		"character classes":      {files: map[string]string{".gitignore": "a[[:digit:]]\nb[x-z_0]\n[!a-z]q\nc[d", "a1": "", "ab": "", "b_": "", "ba": "", "1q": "", "aq": "", "c[d": ""}},
		"braces":                 {files: map[string]string{".gitignore": "{a,b}", "{a,b}": "", "a": ""}},
		"double stars":           {files: map[string]string{".gitignore": "x/**/y/**/z\n**/a/**/b", "x/y/z": "", "x/1/y/z": "", "x/y/1/z": "", "q/a/b": "", "q/b": ""}},
		"rule with a path":       {files: map[string]string{".gitignore": "data/*\n!data/\n/foo/f*\n!foo\n", "data/secret.csv": "", "foo/f1": "", "foo/a": ""}},
		"rule for all inside":    {files: map[string]string{".gitignore": "build/**\n!build/keep/\n", "build/keep/secret": "", "build/x": ""}},
		"one file kept from all": {files: map[string]string{".gitignore": ".vscode/**\n!.vscode/settings.json\n", ".vscode/settings.json": "", ".vscode/x": ""}},
		"all inside, by name":    {files: map[string]string{".gitignore": "a/**\n!.env\n", "a/.env/secret": "", "a/x": ""}},
		"unknown class":          {files: map[string]string{".gitignore": "a[[:punct:]]\n", "a!": "", "b": ""}},
		"indented rule":          {files: map[string]string{".gitignore": "  dist\n", "dist/wanted.js": "", "  dist": ""}},
		"carriage return name":   {files: map[string]string{".gitignore": "Icon\r\r\n", "Icon\r": "", "src/Icon/a": ""}},
	} {
		t.Run(name, func(t *testing.T) {
			repo := newRepo(t, c.files, c.tracked...)
			// before has the rules but none of the files yet, so nothing but the
			// translation can answer for them.
			before := maps.Clone(c.files)
			maps.DeleteFunc(before, func(name, _ string) bool { return path.Base(name) != ".gitignore" })
			now, later := rulesFor(t, repo), rulesFor(t, newRepo(t, before))
			listed, _, err := wantedFiles(repo)
			if err != nil {
				t.Fatal(err)
			}
			for i := range listed {
				listed[i] = norm.NFC.String(listed[i])
			}
			err = filepath.WalkDir(repo, func(file string, d fs.DirEntry, err error) error {
				if err != nil || d.Name() == ".git" {
					return filepath.SkipDir
				}
				rel, _ := filepath.Rel(repo, file)
				if d.IsDir() {
					return nil
				}
				want := slices.Contains(listed, rel)
				if want == now.ignores(rel) {
					t.Errorf("%q: git lists it = %v, Syncthing sends it = %v", rel, want, !want)
				}
				if !want && !later.ignores(rel) {
					t.Errorf("%q: Syncthing would send it if it was created later", rel)
				}
				if want && len(c.tracked) == 0 && later.ignores(rel) {
					t.Errorf("%q: Syncthing would skip it if it was created later", rel)
				}
				return nil
			})
			if err != nil {
				t.Fatal(err)
			}
		})
	}
}

// A repository inside this one has ignore rules that repo-sync does not read.
func TestNestedRepositoryStaysOut(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	if err := saveGlobalRules(); err != nil {
		t.Fatal(err)
	}
	repo := newRepo(t, map[string]string{"a": "", "vendor/lib/.env": "", "vendor/lib/.gitignore": ".env"})
	if _, err := git(filepath.Join(repo, "vendor/lib"), "init", "-q"); err != nil {
		t.Fatal(err)
	}
	m := rulesFor(t, repo)
	if !m.ignores("vendor/lib/.env") || !m.ignores("vendor/lib/.git/config") || m.ignores("a") {
		t.Error("the nested repository syncs, or the outer one does not")
	}
}

// Git lists a conflicted file once per version. That must not stop new rules.
func TestRulesDuringMergeConflict(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	if err := saveGlobalRules(); err != nil {
		t.Fatal(err)
	}
	repo := newRepo(t, map[string]string{".gitignore": "build/\n", "build/kept": "base"}, "build/kept")
	kept := filepath.Join(repo, "build/kept")
	commit := []string{"-c", "user.name=t", "-c", "user.email=t@example.invalid", "commit", "-qam", "x"}
	run := func(args ...string) {
		t.Helper()
		if _, err := git(repo, args...); err != nil {
			t.Fatal(err)
		}
	}
	run(commit...)
	run("checkout", "-qb", "other")
	os.WriteFile(kept, []byte("other"), 0o644)
	run(commit...)
	run("checkout", "-q", "-")
	os.WriteFile(kept, []byte("mine"), 0o644)
	run(commit...)
	if _, err := git(repo, "merge", "other"); err == nil {
		t.Fatal("expected a merge conflict")
	}
	if m := rulesFor(t, repo); m.ignores("build/kept") || !m.ignores("build/junk") {
		t.Error("wrong rules during a merge conflict")
	}
}

// Files that appear after the last rebuild depend on the translated rules alone.
func TestRulesCoverFilesThatDoNotExistYet(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	if err := saveGlobalRules(); err != nil {
		t.Fatal(err)
	}
	m := rulesFor(t, newRepo(t, map[string]string{
		".gitignore":     "logs\nnode_modules/\n.env*\n!.env.example\n*.log\n!keep.log\n.*\n!.github/\n!.gitignore\n",
		"app/.gitignore": "/gen\n",
	}))
	for file, ignored := range map[string]bool{
		".env":                        true,
		"app/.env.local":              true,
		"node_modules/x/keep.log":     true, // an exception can't reach into an ignored folder
		"a.log":                       true,
		"keep.log":                    false,
		"app/gen/x":                   true,
		"gen/x":                       false,
		".github/.env":                true,
		".github/ci.yml":              false,
		".git/logs/HEAD":              false, // the logs rule must not reach into .git
		".git/index.lock":             true,
		".git/worktrees/a/HEAD":       true,
		".git/refs/heads/.env/branch": false,
	} {
		if got := m.ignores(file); got != ignored {
			t.Errorf("%s: ignored = %v, want %v", file, got, ignored)
		}
	}
}
