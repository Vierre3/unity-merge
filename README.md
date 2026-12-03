# unity-merge

A 3-way git merge driver for Unity scenes and prefabs, written in Haskell.

Git merges text line by line. Unity files are lists of objects identified by
`fileID`, so a line merge can interleave or drop objects. `unity-merge` parses
the files into objects and merges them **object by object**, then checks that
no reference points to a deleted object.

## Build & test

```bash
stack build
stack test
stack install   # copies unity-merge to ~/.local/bin
```

## Use it in a Unity repo

Unity settings first: *Asset Serialization = Force Text*, *Version Control = Visible Meta Files*.

`.gitattributes` (commit it):

```
*.unity   merge=unityyaml
*.prefab  merge=unityyaml
*.asset   merge=unityyaml
```

Once per clone:

```bash
git config merge.unityyaml.driver "unity-merge %O %A %B %P"
```

Git now calls `unity-merge` automatically during `merge`, `pull` and `rebase`.
Exit 0 = clean merge, exit 1 = conflicts. Each one is listed on stderr with the object's type,
fileID and name, the field, and what each side has there that the other lacks; "ours" is kept.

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

The tool refuses (exit 2, your file untouched, git reports a conflict) anything that is not
Unity YAML: binary assets, Git LFS pointers.

## Current rules (milestone 1)

| base / ours / theirs              | result                     |
|-----------------------------------|----------------------------|
| only one side changed an object   | take that side             |
| both made the same change         | take it                    |
| both changed different fields     | both changes kept          |
| both changed `m_Children`, `m_Component` or `m_Roots` | merged as a set: items added by either side kept, removed by either side dropped |
| both changed a prefab instance's overrides (`m_Modification`) | merged property by property; same property changed differently = conflict |
| both changed a block of fields (a `key:` line with fields indented under it) | merged field by field, at any depth |
| one side saved with Windows line endings, the other without | merged line by line; the result keeps ours' line endings |
| both changed the same field       | conflict (field, ours kept)|
| changed on one side, deleted on the other | conflict            |
| added on one side                 | kept                       |
| both added an object with the same `fileID` but a different class | both kept; theirs gets the next free `fileID` and its references follow |
| deleted on one side, untouched    | deleted                    |
| the merge leaves a reference to a missing `fileID` | conflict (dangling ref); references a side had already broken are not reported |
| the merge leaves a Transform listed under one parent while its `m_Father` is another | conflict (both sides moved it) |

## Next milestones

1. **Real fixtures**: take broken merges from your own project history as test cases.
2. **Prefab instances**: `stripped` objects, and the `m_AddedGameObjects` / `m_AddedComponents` /
   `m_Removed*` lists inside `m_Modification` (property overrides are already merged).
