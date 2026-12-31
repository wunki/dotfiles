// Command repo-sync shares git repositories between computers with Syncthing.
//
// Every repository becomes its own Syncthing folder, with the always-on hub
// ("sam") in the middle. The working files and .git travel; whatever git
// ignores stays local. Syncthing can't read .gitignore correctly, so repo-sync
// turns git's rules into a .stignore file, and "repo-sync watch" rebuilds that
// file as soon as a .gitignore changes.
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

	"golang.org/x/text/unicode/norm"
)

const (
	hub = "sam"
	// Repositories of this GitHub owner are stored encrypted on the hub.
	encryptedOwner = "workera-ai"

	usage = `Usage: repo-sync <command>

  add [--encrypted|--plain] [PATH]
                  Sync a repository through ` + hub + `. Repositories of
                  ` + encryptedOwner + ` are encrypted there unless you say --plain.
  status          Show sync state, and compare it with what git tracks.
  refresh         Rebuild all ignore rules now. Run it after changing your
                  global gitignore; .gitignore changes need nothing.
  remove NAME     Stop syncing a repository. Its files stay on both sides.
  watch           Keep ignore rules current. Runs in the background.
`
)

func main() {
	if err := run(os.Args[1:]); err != nil {
		fmt.Fprintln(os.Stderr, "repo-sync:", err)
		os.Exit(1)
	}
}

func run(args []string) error {
	if len(args) == 0 {
		return errors.New("no command given\n\n" + usage)
	}
	command, args := args[0], args[1:]
	switch {
	case command == "add":
		return add(args)
	case command == "remove" && len(args) == 1:
		return remove(args[0])
	case command == "status" && len(args) == 0:
		return status()
	case command == "refresh" && len(args) == 0:
		if err := saveGlobalRules(); err != nil {
			return err
		}
		return refresh(nil)
	case command == "watch" && len(args) == 0:
		return watch()
	case command == "help" || command == "-h" || command == "--help":
		fmt.Print(usage)
		return nil
	}
	return fmt.Errorf("can't run %q\n\n%s", strings.Join(append([]string{command}, args...), " "), usage)
}

var (
	folderName  = regexp.MustCompile(`^[A-Za-z0-9._-]+$`)
	remoteOwner = regexp.MustCompile(`[:/]([^/:]+)/[^/]+/?$`)
)

func add(args []string) error {
	dir, mode := ".", ""
	for _, arg := range args {
		switch {
		case (arg == "--encrypted" || arg == "--plain") && mode == "":
			mode = arg
		case !strings.HasPrefix(arg, "-") && dir == ".":
			dir = arg
		default:
			return fmt.Errorf("add does not understand %q\n\n%s", arg, usage)
		}
	}
	repo, err := filepath.Abs(dir)
	if err != nil {
		return err
	}
	if info, err := os.Stat(filepath.Join(repo, ".git")); err != nil || !info.IsDir() {
		return fmt.Errorf("%s is not the root of a git repository (linked worktrees can't sync)", repo)
	}
	name := filepath.Base(repo)
	if !folderName.MatchString(name) {
		return fmt.Errorf("%q can't be a folder name on %s; use letters, digits, dot, dash or underscore", name, hub)
	}

	// Check both sides before changing anything.
	for where, call := range map[string]api{"this computer": localAPI, hub: hubAPI} {
		var folders []folder
		if err := call("GET", "config/folders", nil, &folders); err != nil {
			return err
		}
		if slices.ContainsFunc(folders, func(f folder) bool { return f.ID == name }) {
			return fmt.Errorf("Syncthing on %s already has a folder named %s. Joining a repository that another computer shared is not built yet; don't accept it in Syncthing's own page, because then nothing filters ignored files", where, name)
		}
	}
	// The rules of a repository inside this one are not read, and its .git
	// would not be protected.
	nested, err := gitFiles(repo, "ls-files", "-z", "-o", "--exclude-standard", "--directory")
	if err != nil {
		return err
	}
	for _, dir := range nested {
		if _, err := os.Stat(filepath.Join(repo, dir, ".git")); strings.HasSuffix(dir, "/") && err == nil {
			return fmt.Errorf("%s contains another repository, %s; repo-sync can't sync those", name, dir)
		}
	}
	if _, err := os.Stat(filepath.Join(repo, ".gitmodules")); err == nil {
		return fmt.Errorf("%s has submodules; repo-sync can't sync those", name)
	}
	existing, err := onHub(fmt.Sprintf(`ls -A "$HOME/Code/%s" 2>/dev/null || true`, name), "")
	if err != nil {
		return err
	}
	if len(existing) > 0 {
		return fmt.Errorf("~/Code/%s on %s already has files in it", name, hub)
	}
	var me, hubStatus systemStatus
	if err := localAPI("GET", "system/status", nil, &me); err != nil {
		return err
	}
	if err := hubAPI("GET", "system/status", nil, &hubStatus); err != nil {
		return err
	}
	if err := saveGlobalRules(); err != nil {
		return err
	}

	encrypted := mode == "--encrypted"
	if mode == "" {
		remotes, err := git(repo, "remote", "-v") // name, tab, URL, " (fetch)"
		if err != nil {
			return err
		}
		for line := range strings.Lines(remotes) {
			fields := strings.Fields(line)
			owner := remoteOwner.FindStringSubmatch(fields[1])
			encrypted = encrypted || owner != nil && strings.EqualFold(owner[1], encryptedOwner)
		}
	}
	password, hubType := "", "sendreceive"
	if encrypted {
		hubType = "receiveencrypted"
		if password, err = encryptionPassword(); err != nil {
			return err
		}
	}

	if err := prepare(repo); err != nil {
		return err
	}
	if _, err := writeStignore(repo); err != nil {
		return err
	}
	if err := hubAPI("POST", "config/folders", folder{
		ID: name, Label: name + managedSuffix, Path: "~/Code/" + name, Type: hubType,
		Devices: []folderDevice{{DeviceID: hubStatus.MyID}, {DeviceID: me.MyID}},
	}, nil); err != nil {
		return err
	}
	if err := localAPI("POST", "config/folders", folder{
		ID: name, Label: name + managedSuffix, Path: repo,
		Devices: []folderDevice{{DeviceID: me.MyID}, {DeviceID: hubStatus.MyID, EncryptionPassword: password}},
	}, nil); err != nil {
		if undo := hubAPI("DELETE", "config/folders/"+name, nil, nil); undo != nil {
			err = fmt.Errorf("%w; and %s still has the folder, run \"repo-sync remove %s\": %w", err, hub, name, undo)
		}
		return err
	}
	if err := waitUntilStarted(name); err != nil {
		return err
	}

	note := "readable there"
	if encrypted {
		note = "encrypted there"
	}
	fmt.Printf("%s now syncs with %s, %s.\n", name, hub, note)
	return reportEnvFiles(repo)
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

// prepare changes the repository's own git settings so that git on two
// computers can share one .git.
func prepare(repo string) error {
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
	ignored, err := gitFiles(repo, "ls-files", "-z", "-oi", "--exclude-standard", "--directory")
	if err != nil {
		return err
	}
	env := slices.DeleteFunc(ignored, func(f string) bool { return !strings.HasPrefix(filepath.Base(f), ".env") })
	if len(env) > 0 {
		fmt.Println("Not synced, because git ignores them:", strings.Join(env, ", "))
	}
	return nil
}

// managedSuffix marks folders repo-sync added, in the label Syncthing shows.
// The .stignore can't be the mark: "git clean -x" deletes it, and that is when
// repo-sync must still know the folder.
const managedSuffix = " (repo-sync)"

func managedFolders() ([]folder, error) {
	var folders []folder
	if err := localAPI("GET", "config/folders", nil, &folders); err != nil {
		return nil, err
	}
	return slices.DeleteFunc(folders, func(f folder) bool { return !strings.HasSuffix(f.Label, managedSuffix) }), nil
}

// restoreMissing brings back what "git clean -x" deletes. Without .stignore,
// Syncthing sends everything, ignored files included.
func restoreMissing() error {
	folders, err := managedFolders()
	if err != nil {
		return err
	}
	var failures []error
	for _, f := range folders {
		missing := func(name string) bool {
			_, err := os.Stat(filepath.Join(f.Path, name))
			return errors.Is(err, fs.ErrNotExist)
		}
		if missing(".git") || !missing(".stignore") && !missing(".stfolder") {
			continue // nothing lost, or the repository itself is gone and Syncthing must stop
		}
		// The rules come first: Syncthing stays stopped until its marker
		// folder .stfolder is back.
		_, err := writeStignore(f.Path)
		if err == nil {
			err = os.MkdirAll(filepath.Join(f.Path, ".stfolder"), 0o755)
		}
		if err == nil {
			err = localAPI("POST", "db/scan?folder="+url.QueryEscape(f.ID), nil, nil)
		}
		if err != nil {
			failures = append(failures, fmt.Errorf("restore %s: %w", f.ID, err))
			continue
		}
		fmt.Printf("%s: restored .stignore and .stfolder\n", f.ID)
	}
	return errors.Join(failures...)
}

// refresh rebuilds .stignore for the named folders, or for all when names is
// nil. One broken repository does not stop the others.
func refresh(names map[string]bool) error {
	folders, err := managedFolders()
	if err != nil {
		return err
	}
	var failures []error
	for _, f := range folders {
		if names != nil && !names[f.ID] {
			continue
		}
		changed, err := writeStignore(f.Path)
		if err == nil && changed {
			fmt.Printf("%s: ignore rules updated\n", f.ID)
			err = localAPI("POST", "db/scan?folder="+url.QueryEscape(f.ID), nil, nil)
		}
		if err != nil {
			failures = append(failures, fmt.Errorf("refresh %s: %w", f.ID, err))
		}
	}
	return errors.Join(failures...)
}

type diskEvent struct {
	ID   int `json:"id"`
	Data struct {
		Folder string `json:"folder"`
		Path   string `json:"path"`
	} `json:"data"`
}

// changesIgnoreRules includes .git/index because committing an ignored file,
// or removing one, changes which files need an exception.
func changesIgnoreRules(path string) bool {
	return path == ".git/index" || path == ".git/info/exclude" || filepath.Base(path) == ".gitignore"
}

// watch rebuilds ignore rules whenever Syncthing reports a change to them,
// made here or on another computer. It sleeps inside Syncthing's event call.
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
	for {
		// A full rebuild at the start catches changes made while nothing was
		// watching. Later ones pick up newly ignored paths that raise no event.
		if time.Since(lastFull) > 5*time.Minute {
			logFailure(refresh(nil))
			lastFull = time.Now()
		}
		logFailure(restoreMissing())
		var events []diskEvent
		if err := localAPI("GET", fmt.Sprintf("events/disk?since=%d&timeout=3", since), nil, &events); err != nil {
			return err // Syncthing restarted, so its event numbers start over
		}
		if len(events) > 0 && events[0].ID != since+1 {
			lastFull = time.Time{} // Syncthing keeps 1000 events, and some are gone
		}
		changed := map[string]bool{}
		for _, e := range events {
			since = e.ID
			if changesIgnoreRules(e.Data.Path) {
				changed[e.Data.Folder] = true
			}
		}
		if len(changed) > 0 {
			logFailure(refresh(changed))
		}
	}
}

func logFailure(err error) {
	if err != nil {
		fmt.Fprintf(os.Stderr, "repo-sync: %s %v\n", time.Now().Format(time.DateTime), err)
	}
}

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

	folders, err := managedFolders()
	if err != nil {
		return err
	}
	for _, f := range folders {
		if err := folderStatus(f, hubID); err != nil {
			return fmt.Errorf("status of %s: %w", f.ID, err)
		}
	}
	return nil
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
	synced, err := syncedFiles(f.ID)
	if err != nil {
		return err
	}
	listed, err := gitFiles(f.Path, "ls-files", "-z", "-co", "--exclude-standard")
	if err != nil {
		return err
	}

	var problems []string
	if state.Error != "" {
		problems = append(problems, "error: "+state.Error)
	}
	if _, err := os.Stat(filepath.Join(f.Path, ".stignore")); err != nil {
		problems = append(problems, "IGNORED FILES ARE NOT FILTERED, run \"repo-sync refresh\": "+err.Error())
	}
	expected := map[string]bool{}
	for _, file := range listed {
		if _, err := os.Lstat(filepath.Join(f.Path, file)); err != nil || strings.HasSuffix(file, "/") {
			continue // deleted but not committed yet, or a nested repository
		}
		// macOS and Syncthing can spell accented letters with different bytes.
		file = norm.NFC.String(file)
		expected[file] = true
		if !synced[file] {
			problems = append(problems, "git tracks it, Syncthing skips it: "+file)
		}
	}
	count := 0
	for file := range synced {
		inGit := strings.HasPrefix(file, ".git/")
		if !inGit {
			count++
		}
		switch {
		case strings.Contains(file, ".sync-conflict-"):
			problems = append(problems, "conflict copy: "+file)
		case !inGit && !expected[file]:
			problems = append(problems, "git ignores it, Syncthing sends it: "+file)
		}
	}
	slices.Sort(problems)

	// Rounded down, so 100% always means that nothing is left to send.
	fmt.Printf("%s: %s, %s has %d%%, %d files\n", f.ID, state.State, hub, int(remote.Completion), count)
	for i, problem := range problems {
		if i == 10 {
			fmt.Printf("  and %d more\n", len(problems)-i)
			break
		}
		fmt.Println("  " + problem)
	}
	return nil
}

// remove takes this computer out of a shared folder. The hub drops the folder
// when no other computer uses it. The hub goes first, so that a failure there
// leaves the local folder in place and remove can run again.
func remove(name string) error {
	var me, hubStatus systemStatus
	if err := localAPI("GET", "system/status", nil, &me); err != nil {
		return err
	}
	if err := hubAPI("GET", "system/status", nil, &hubStatus); err != nil {
		return err
	}
	found := false
	for _, side := range []struct {
		call api
		self string
	}{{hubAPI, hubStatus.MyID}, {localAPI, me.MyID}} {
		var folders []folder
		if err := side.call("GET", "config/folders", nil, &folders); err != nil {
			return err
		}
		i := slices.IndexFunc(folders, func(f folder) bool {
			return f.ID == name && strings.HasSuffix(f.Label, managedSuffix)
		})
		if i < 0 {
			continue
		}
		found = true
		others := slices.DeleteFunc(slices.Clone(folders[i].Devices), func(d folderDevice) bool { return d.DeviceID == me.MyID })
		var err error
		if side.self == hubStatus.MyID && len(others) > 1 { // the hub itself and another computer
			change := map[string][]folderDevice{"devices": others}
			err = side.call("PATCH", "config/folders/"+url.PathEscape(name), change, nil)
		} else {
			err = side.call("DELETE", "config/folders/"+url.PathEscape(name), nil, nil)
		}
		if err != nil {
			return err
		}
	}
	if !found {
		return fmt.Errorf("%s is not a repository that repo-sync added", name)
	}
	fmt.Printf("%s no longer syncs. Its files on %s are still in ~/Code/%s.\n", name, hub, name)
	return nil
}
