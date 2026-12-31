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
	"os"
	"strings"
)

const (
	hub = "sam"

	usage = `Usage: repo-sync <command>

  setup           Connect Syncthing on this computer to ` + hub + `.
  add [PATH]      Sync a repository through ` + hub + `.
  join NAME       Fetch a repository that another computer added, into the same
                  place below ~/Code.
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
	case command == "setup" && len(args) == 0:
		return setup()
	case command == "add" && len(args) == 0:
		return add(".")
	case command == "add" && len(args) == 1:
		return add(args[0])
	case command == "join" && len(args) == 1:
		return join(args[0])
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
