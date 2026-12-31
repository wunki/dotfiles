package main

import (
	"fmt"
	"path"
	"regexp"
	"slices"
	"strings"
)

// rule is one .gitignore line in Syncthing's pattern language.
type rule struct {
	exception bool     // the line started with "!"
	patterns  []string // everything the line stands for, relative to the repository
	prefix    string   // directory of the .gitignore, "" or ending in a slash
	anyDepth  string   // the pattern when it matches a name at any depth, else ""
	shapes    []string // what each path component can look like; see translateGlob
}

func (r rule) sign() string {
	if r.exception {
		return "!"
	}
	return ""
}

// lastShape is what the name of a matching file can look like.
func (r rule) lastShape() string { return r.shapes[len(r.shapes)-1] }

// parseRule translates a .gitignore line. ok is false when the line matches
// nothing, as with blanks and comments.
func parseRule(line, prefix string) (r rule, ok bool) {
	r.prefix = prefix
	for strings.HasSuffix(line, " ") && !strings.HasSuffix(line, `\ `) {
		line = strings.TrimSuffix(line, " ")
	}
	if strings.HasPrefix(line, "#") {
		return rule{}, false
	}
	if rest, found := strings.CutPrefix(line, "!"); found {
		r.exception, line = true, rest
	}
	// Syncthing can't say "directories only", so "build/" also matches a file
	// named build. buildStignore corrects that for files git lists.
	trimmed := strings.TrimRight(line, "/")
	directoryOnly := trimmed != line
	rooted := strings.Contains(trimmed, "/")
	trimmed = strings.TrimLeft(trimmed, "/")
	if trimmed == "" {
		return rule{}, false
	}
	pattern, shape, ok := translateGlob(trimmed)
	if !ok {
		return rule{}, false
	}
	_, prefixShape, _ := translateGlob(prefix)
	r.shapes = strings.Split(strings.ToLower(prefixShape+shape), "/")
	if r.exception && directoryOnly && strings.Trim(r.lastShape(), "*") == "" {
		// "!*/" lets git look inside directories. Syncthing does that by
		// itself, and would read the line as "keep everything".
		return rule{}, false
	}
	if !rooted {
		r.anyDepth = pattern
		if strings.ContainsRune("!#(", rune(pattern[0])) {
			pattern = `\` + pattern // Syncthing reads these as commands at the start of a line
		}
		if prefix == "" {
			r.patterns = []string{pattern}
		} else {
			r.patterns = []string{"/" + prefix + pattern, "/" + prefix + "**/" + pattern}
		}
		return r, true
	}
	for _, variant := range starVariants(strings.Split(pattern, "/")) {
		r.patterns = append(r.patterns, "/"+prefix+variant)
	}
	return r, true
}

// starVariants spells out "a/**/b" as both "a/**/b" and "a/b", because in git
// the ** also stands for no directory at all.
func starVariants(parts []string) []string {
	if len(parts) == 1 {
		return parts
	}
	var variants []string
	for _, rest := range starVariants(parts[1:]) {
		variants = append(variants, parts[0]+"/"+rest)
		if parts[0] == "**" {
			variants = append(variants, rest)
		}
	}
	return variants
}

var globCharacters = regexp.MustCompile(`[\\*?\[\]{},]`)

func escapeGlob(s string) string { return globCharacters.ReplaceAllString(s, `\$0`) }

// translateGlob converts git's glob syntax. shape is the same glob with each
// character class as "?" and each escaped wildcard as a plain character. ok is
// false for a glob that git itself never matches.
func translateGlob(glob string) (pattern, shape string, ok bool) {
	var p, s strings.Builder
	runes := []rune(glob)
	for i := 0; i < len(runes); i++ {
		switch c := runes[i]; c {
		case '\\':
			if i++; i == len(runes) {
				return "", "", false
			}
			p.WriteString(escapeGlob(string(runes[i])))
			s.WriteRune(literal(runes[i]))
		case '*':
			start := i
			for i+1 < len(runes) && runes[i+1] == '*' {
				i++
			}
			// ** is special only as a whole path component.
			wholePart := (start == 0 || runes[start-1] == '/') && (i+1 == len(runes) || runes[i+1] == '/')
			if i > start && wholePart {
				p.WriteString("**")
				s.WriteString("**")
			} else {
				p.WriteString("*")
				s.WriteRune('*')
			}
		case '[':
			class, end, ok := translateClass(runes, i)
			if !ok {
				return "", "", false
			}
			p.WriteString(class)
			s.WriteRune('?')
			i = end
		case '?':
			p.WriteRune(c)
			s.WriteRune(c)
		default:
			p.WriteString(escapeGlob(string(c)))
			s.WriteRune(c)
		}
	}
	return p.String(), s.String(), true
}

// literal stands in for an escaped wildcard in a shape.
func literal(r rune) rune {
	switch r {
	case '*':
		return '\x01'
	case '?':
		return '\x02'
	}
	return r
}

var namedClasses = map[string][]string{
	"alnum": {"[a-z]", "[A-Z]", "[0-9]"}, "alpha": {"[a-z]", "[A-Z]"}, "digit": {"[0-9]"},
	"lower": {"[a-z]"}, "upper": {"[A-Z]"}, "xdigit": {"[0-9]", "[a-f]", "[A-F]"}, "space": {" ", "\t"}, "blank": {" ", "\t"},
}

// translateClass converts the [...] that starts at runes[start]. Syncthing's
// classes hold either one range or plain characters, so a class becomes a list
// of alternatives, such as {[a-z],_}.
func translateClass(runes []rune, start int) (class string, end int, ok bool) {
	i := start + 1
	negated := i < len(runes) && (runes[i] == '!' || runes[i] == '^')
	if negated {
		i++
	}
	var items []string
	for first := true; ; first = false {
		if i >= len(runes) {
			return "", 0, false // never closed
		}
		if runes[i] == ']' && !first {
			break
		}
		if runes[i] == '[' && i+1 < len(runes) && runes[i+1] == ':' {
			if name, _, closed := strings.Cut(string(runes[i+2:]), ":]"); closed {
				members, known := namedClasses[name]
				if !known {
					members, negated = []string{"?"}, false // wider, so nothing ignored gets out
				}
				items = append(items, members...)
				i += len([]rune(name)) + 4
				continue
			}
		}
		if runes[i] == '\\' && i+1 < len(runes) {
			i++
		}
		low := runes[i]
		if i+2 < len(runes) && runes[i+1] == '-' && runes[i+2] != ']' {
			items = append(items, fmt.Sprintf("[%c-%c]", low, runes[i+2]))
			i += 3
			continue
		}
		items = append(items, escapeGlob(string(low)))
		i++
	}
	switch {
	case !negated:
		return "{" + strings.Join(items, ",") + "}", i, true
	case len(items) == 1 && strings.HasPrefix(items[0], "["):
		return "[!" + items[0][1:], i, true
	case !slices.ContainsFunc(items, func(item string) bool { return len([]rune(item)) > 1 }):
		return "[!" + strings.Join(items, "") + "]", i, true
	}
	return "?", i, true // wider than git's class, so nothing ignored gets out
}

// shapesOverlap reports whether one file name could match both shapes.
func shapesOverlap(a, b string) bool {
	x, y := []rune(a), []rune(b)
	// reach[j] is whether x[:i] and y[:j] can match the same text.
	reach := make([]bool, len(y)+1)
	reach[0] = true
	for j := range y {
		reach[j+1] = reach[j] && y[j] == '*'
	}
	for _, c := range x {
		next := make([]bool, len(y)+1)
		next[0] = reach[0] && c == '*'
		for j, d := range y {
			if c == '*' || d == '*' {
				next[j+1] = next[j] || reach[j+1]
			} else {
				next[j+1] = reach[j] && (c == d || c == '?' || d == '?')
			}
		}
		reach = next
	}
	return reach[len(y)]
}

// orderRules turns git's rules, lowest priority first, into .stignore lines.
// In git the last match wins; in Syncthing the first one does.
//
// In git an exception also can't bring back a file whose directory is ignored.
// So a rule goes above every exception that can't match the same name. This
// also lets Syncthing skip a new node_modules instead of searching it.
//
// One case is left to the next rebuild: with "build*" and "!build-keep", a new
// build-x/build-keep syncs.
func orderRules(rules []rule) []string {
	var ordered []rule // highest priority first
	for _, r := range slices.Backward(rules) {
		at := len(ordered)
		for !r.exception && at > 0 && !(ordered[at-1].exception && shapesOverlap(ordered[at-1].lastShape(), r.lastShape())) {
			at--
		}
		ordered = slices.Insert(ordered, at, r)
	}
	var lines []string
	for i, r := range ordered {
		if r.exception {
			for _, lower := range ordered[i+1:] {
				lines = append(lines, repeatInside(r, lower)...)
			}
		}
		for _, p := range r.patterns {
			lines = append(lines, r.sign()+p)
		}
	}
	return lines
}

// repeatInside returns lines that keep a lower rule working inside a directory
// that exception brings back. "!.github" keeps everything in .github in
// Syncthing, but in git a rule such as ".env" still applies there.
func repeatInside(exception, lower rule) []string {
	// A name rule such as ".env" acts like "**/.env" below its .gitignore.
	if lower.anyDepth != "" {
		if !strings.HasPrefix(exception.prefix, lower.prefix) {
			return nil
		}
		return below(exception, lower, "**/"+lower.anyDepth)
	}
	if !lower.reachesInside(exception) {
		return nil
	}
	stars := slices.Index(lower.shapes, "**")
	if stars >= 0 && exception.anyDepth == "" && stars < len(exception.shapes) {
		// The ** can stand for the directory itself, so what follows it applies
		// at any depth in there.
		parts := strings.Split(strings.TrimPrefix(lower.patterns[0], "/"), "/")
		return below(exception, lower, strings.Join(parts[stars:], "/"))
	}
	var lines []string
	for _, p := range lower.patterns {
		// "data/*" goes above "!data", but must not hide data/data, which the
		// exception brings back too.
		dir, last := path.Split(p)
		if !lower.exception && exception.anyDepth != "" && strings.HasPrefix(dir, "/"+exception.prefix) {
			if last == "**" {
				lines = append(lines, dir+exception.anyDepth+"/**")
			}
			lines = append(lines, "!"+dir+exception.anyDepth)
		}
		lines = append(lines, lower.sign()+p)
	}
	return lines
}

// below applies rest, which starts with **, inside what exception matches.
func below(exception, lower rule, rest string) []string {
	var lines []string
	for _, p := range exception.patterns {
		for _, variant := range starVariants(strings.Split(rest, "/")) {
			lines = append(lines, lower.sign()+p+"/"+variant)
		}
	}
	return lines
}

// reachesInside reports whether r, a rule with a path, can match something in a
// directory that exception matches.
func (r rule) reachesInside(exception rule) bool {
	parents := r.shapes[:len(r.shapes)-1]
	if exception.anyDepth != "" {
		return r.lastShape() == "**" ||
			slices.ContainsFunc(parents, func(s string) bool { return shapesOverlap(s, exception.lastShape()) })
	}
	for i, s := range exception.shapes {
		if s == "**" || i < len(r.shapes) && r.shapes[i] == "**" {
			return true // any number of directories, so the rest can line up
		}
		if i >= len(parents) || !shapesOverlap(s, parents[i]) {
			return false
		}
	}
	return true
}
