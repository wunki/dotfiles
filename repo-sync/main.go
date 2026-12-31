// Command repo-sync shares git repositories between computers with Syncthing.
//
// Every repository becomes its own Syncthing folder, with an always-on server,
// the hub, in the middle. The working files and .git travel; whatever git
// ignores stays local. Syncthing can't read .gitignore correctly, so repo-sync
// turns git's rules into a .stignore file, and "repo-sync watch" rebuilds that
// file as soon as a .gitignore changes.
package main

import (
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"
)

const usage = `Usage: repo-sync <command>

  setup                 Connect Syncthing on this computer to the hub.
  add [PATH [HUB-PATH]] Sync a repository through the hub, in the same subfolder
                        there, or in HUB-PATH.
  join NAME [PATH]      Fetch a repository that another computer added, into the
                        same subfolder here, or into PATH.
  status                Show sync state, and compare it with what git tracks.
  refresh               Rebuild all ignore rules now. Run it after changing your
                        global gitignore; .gitignore changes need nothing.
  remove NAME           Stop syncing a repository. Its files stay on both sides.
  watch                 Keep ignore rules current. Runs in the background.

The hub and the default folders are set in ~/.config/repo-sync/config.
`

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
	arg := func(i int) string { // "" when it is not given
		if i < len(args) {
			return args[i]
		}
		return ""
	}
	// The background job runs without settings, so that a mistake in them can't
	// stop it from keeping the ignore rules current.
	if slices.Contains([]string{"setup", "add", "join", "remove", "status"}, command) {
		if err := loadSettings(); err != nil {
			return err
		}
	}
	switch {
	case command == "setup" && len(args) == 0:
		return setup()
	case command == "add" && len(args) <= 2:
		return add(arg(0), arg(1))
	case command == "join" && (len(args) == 1 || len(args) == 2):
		return join(args[0], arg(1))
	case command == "remove" && len(args) == 1:
		return remove(args[0])
	case command == "status" && len(args) == 0:
		return status()
	case command == "refresh" && len(args) == 0:
		if err := saveGlobalRules(); err != nil {
			return err
		}
		return refresh(everyFolder)
	case command == "watch" && len(args) == 0:
		return watch()
	case command == "help" || command == "-h" || command == "--help":
		fmt.Print(usage)
		return nil
	}
	return fmt.Errorf("can't run %q\n\n%s", strings.Join(append([]string{command}, args...), " "), usage)
}
