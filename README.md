# unity-merge

A 3-way git merge driver for Unity scenes and prefabs, written in Haskell.

Git merges text line by line. Unity files are lists of objects identified by
`fileID`, so a line merge can interleave or drop objects. `unity-merge` parses
the files into objects and merges them **object by object**, then checks that
no reference points to a deleted object.

## Install

**Linux / macOS**

```bash
curl -fsSL https://raw.githubusercontent.com/Vierre3/unity-merge/main/install.sh | sh
```

**Windows** (PowerShell)

```powershell
irm https://raw.githubusercontent.com/Vierre3/unity-merge/main/install.ps1 | iex
```

Both download the ready-built binary from the latest
[release](https://github.com/Vierre3/unity-merge/releases) (Linux and macOS on Intel or ARM,
Windows on x86-64). You can also download it from there by hand and put it anywhere on your PATH;
on macOS, a file downloaded with a browser first needs `xattr -d com.apple.quarantine unity-merge`.

## Use it

Unity settings first: *Asset Serialization = Force Text*, *Version Control = Visible Meta Files*.

In a Unity repository:

```bash
unity-merge install
```

This registers the merge driver in the repository's git config and adds the Unity file patterns
(`*.unity`, `*.prefab`, `*.asset`) to its `.gitattributes`. Commit `.gitattributes`; each teammate
then runs `unity-merge install` once in their clone. Or set it up once for all your repositories:

```bash
unity-merge install --global
```

To try it first without changing anything the team sees, set it up for your clone only: the
patterns go in `.git/info/attributes`, which git never commits.

```bash
unity-merge install --local
```

Git now calls `unity-merge` automatically during `merge`, `pull` and `rebase`.
Exit 0 = clean merge, exit 1 = conflicts. Each conflict with two versions is marked in the file
like git does, `<<<<<<< your-branch (conflict N)` / `=======` / `>>>>>>> their-branch`: keep the
lines you want and delete the marker lines (Unity can't open the file until none is left). An
object one branch deleted comes back between markers with everything that goes with it, so
keeping or deleting the block gives a whole scene either way. The report on stderr lists each
conflict by number with the object's name, its line, and what happened on each branch.
A file that is not Unity YAML (a binary, a Git LFS pointer, another program's `.asset`) is merged
by git's normal line merge, exactly as without the tool.

To stop using it: `unity-merge uninstall` (or `uninstall --local` / `uninstall --global`, matching
how you installed it), then delete the
binary if you want it gone.

## Build from source

```bash
stack build
stack test
stack install   # copies unity-merge to ~/.local/bin
```

A release is made by pushing a version tag: `git tag v0.1.0 && git push origin v0.1.0`.
GitHub Actions then tests and builds every binary and attaches it to the release; every push
is also tested on Linux, macOS and Windows.

## If a result looks wrong

The tool only ever writes the file git hands it, so git can always take over again.
`F` is the file, for example `Assets/Scenes/Main.unity`.

Tip: `git merge --no-commit <branch>` stops before committing, so you can look first.
`git diff HEAD -- F` then shows what the merge changed compared to your version.

| You want | Command |
|---|---|
| Cancel the whole merge | `git merge --abort` |
| Redo the whole merge without the tool (git's normal merge, with `<<<<<<<` markers) | `git merge --abort`, then `git -c merge.unityyaml.driver='git merge-file %A %O %B' merge <branch>` |
| Your version of one file | `git checkout HEAD -- F` |
| Their version of one file | `git checkout MERGE_HEAD -- F` |
| git's normal merge for one file the tool reported conflicts on | `git -c merge.unityyaml.driver='git merge-file %A %O %B' checkout -m -- F` |
| Run the tool again on such a file | `git checkout -m -- F` |

After fixing a file by hand, `git add F` and commit as usual. If the merge is already
committed, `git checkout <merge-commit>^1 -- F` brings back your pre-merge version of a file.

## Current rules (milestone 1)

| base / ours / theirs              | result                     |
|-----------------------------------|----------------------------|
| only one side changed an object   | take that side             |
| both made the same change         | take it                    |
| both changed different fields     | both changes kept          |
| both changed `m_Children`, `m_Component` or `m_Roots` | merged as a set: items added by either side kept, removed by either side dropped |
| both changed a prefab instance's overrides (`m_Modification`) | merged property by property; same property changed differently = conflict |
| both changed a prefab instance's added or removed objects or components | merged as sets |
| both changed a block of fields (a `key:` line with fields indented under it) | merged field by field, at any depth |
| one side saved with Windows line endings, the other without | merged line by line; the result keeps ours' line endings |
| both changed the same field       | conflict, both versions between markers |
| changed on one side, deleted on the other | conflict, the object between markers |
| deleted on one side, only lines removed on the other (Unity strips a component whose script is gone) | deleted |
| a stripped stand-in (a prefab part a scene refers to) dropped on one side but still used by the result | kept |
| any other object deleted on one side but still used by the other | conflict, the object between markers |
| added on one side                 | kept                       |
| both added an object with the same `fileID` but a different class | both kept; theirs gets the next free `fileID` and its references follow |
| deleted on one side, untouched    | deleted                    |
| the merge leaves a reference to a missing `fileID` | conflict (dangling ref); references a side had already broken are not reported |
| the merge leaves a Transform listed under one parent while its `m_Father` is another | conflict (both sides moved it) |

## Next milestones

1. **A replay script in the repository**: run every past merge of a local Unity project through the
   tool and compare with git's merge (done by hand so far; no scene data is committed).
