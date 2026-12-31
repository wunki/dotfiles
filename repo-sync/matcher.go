package main

import (
	"fmt"
	"runtime"
	"strings"

	"github.com/gobwas/glob"
	"golang.org/x/text/unicode/norm"
)

// matcher answers what Syncthing does with a path, given a .stignore. It
// follows lib/ignore in Syncthing 2.2.0 and uses the same glob library.
// Importing that package instead would bring in some 40 others.
type matcher struct {
	patterns []matcherPattern
	foldCase bool
}

type matcherPattern struct {
	exception bool
	glob      glob.Glob
}

func newMatcher(lines []string) (*matcher, error) {
	// Syncthing ignores case on macOS and Windows.
	m := &matcher{foldCase: runtime.GOOS == "darwin" || runtime.GOOS == "windows"}
	for _, line := range lines {
		if strings.HasPrefix(line, "//") {
			continue
		}
		pattern, exception := strings.CutPrefix(strings.TrimPrefix(line, "(?d)"), "!")
		pattern = norm.NFC.String(pattern)
		if m.foldCase {
			pattern = strings.ToLower(pattern)
		}
		globs := []string{pattern}
		if rest, rooted := strings.CutPrefix(pattern, "/"); rooted {
			globs = []string{rest}
		} else {
			globs = append(globs, "**/"+pattern)
		}
		for _, g := range globs {
			if !strings.HasSuffix(g, "/**") {
				globs = append(globs, g+"/**")
			}
		}
		for _, g := range globs {
			compiled, err := glob.Compile(g, '/')
			if err != nil {
				return nil, fmt.Errorf("Syncthing can't read the pattern %q: %w", line, err)
			}
			m.patterns = append(m.patterns, matcherPattern{exception, compiled})
		}
	}
	return m, nil
}

func (m *matcher) ignores(file string) bool {
	file = norm.NFC.String(file)
	if m.foldCase {
		file = strings.ToLower(file)
	}
	for _, p := range m.patterns {
		if p.glob.Match(file) {
			return !p.exception
		}
	}
	return false
}
