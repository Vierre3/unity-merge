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
Exit 0 = clean merge, exit 1 = conflicts (listed on stderr, "ours" kept for those objects).

## Current rules (milestone 1)

| base / ours / theirs              | result                     |
|-----------------------------------|----------------------------|
| only one side changed an object   | take that side             |
| both made the same change         | take it                    |
| both changed it differently       | conflict                   |
| added on one side                 | kept                       |
| deleted on one side, untouched    | deleted                    |
| reference to a missing `fileID`   | conflict (dangling ref)    |

## Next milestones

1. **Field-level merge**: parse object bodies as YAML trees so two people editing
   different fields of the same object (or adding children to the same parent) merge cleanly.
2. **List merge by identity**: `m_Children`, `m_Component` merged as sets of fileIDs.
3. **Real fixtures**: take broken merges from your own project history as test cases.
4. **Prefab instances** (`stripped` objects, `m_Modifications`).
