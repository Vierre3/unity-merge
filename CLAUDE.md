# unity-merge

A 3-way git merge driver for Unity YAML files (`.unity`, `.prefab`, `.asset`), in Haskell.
Git calls it as `unity-merge %O %A %B %P %S %X %Y` (base, ours, theirs, path, then the labels
git gives each side: `%X` is `HEAD`, named from the current branch, `%Y` the merged branch); it writes the
result into `%A` and exits 0 (clean) or 1 (conflicts, listed on stderr; 2 = usage error).
`unity-merge install [--local | --global]` / `uninstall [...]` set git up to use it, or stop
(`--local`: this clone only, patterns in `.git/info/attributes`, nothing to commit).

Goal: fix Unity scenes that git's line-based merge silently breaks, and become an
open alternative to Unity's closed-source UnityYAMLMerge.

## Commands

- `stack build` / `stack test` / `stack install` (resolver lts-23.3, GHC 9.8.4)
- Release: push a `v*` tag; `.github/workflows/release.yml` builds Linux/macOS (x86-64, ARM) and
  Windows binaries and attaches them to the release. `ci.yml` tests every push on all three.
  `install.sh` / `install.ps1` download the latest release binary.
  `.github/actions/stack` installs stack and restores the caches (GHC, dependencies, `.stack-work`)
  per runner image; CI uses the release's images so both share them. A tag can only read main's
  caches, so `release-cache` (in ci.yml, main only) builds on the release-only runners (Intel
  macOS, Linux ARM) to keep their caches warm.
- Edit `package.yaml`, not `unity-merge.cabal` (hpack regenerates it).

## Layout

- `src/Unity/Yaml.hs`: split a file into header + objects (`--- !u!<class> &<fileID>`),
  body kept as raw bytes. `renderUnity . parseUnity` must give back the exact input.
  `fields` / `fromFields` cut an object into its top-level fields (key + raw lines) and back;
  `fieldsAt` does the same at a deeper indentation, `cut` is the line-grouping helper under both.
- `src/Unity/Merge.hs`: `threeWay` (the core rule, generic over `Eq a => Maybe a`),
  `mergeKeyed` (that rule over a keyed list; used for objects by fileID and for fields by key),
  `mergeUnity` (object by object, then field by field when both sides changed an object; a
  stripped stand-in one side dropped but the result still uses, with its prefab instance present,
  is put back into the result (after the object before it in ours or base) and the broken
  references it fixes are dropped: Unity drops stand-ins only when nothing uses them),
  `mergeField` (one field at any depth: when both sides changed it, lists in `keyedLists` merge
  item by item, e.g. `m_Children` as a set and a prefab instance's `m_Modifications` by
  target + propertyPath; a block (a bare `key:` line, then fields indented deeper, such as
  `m_Modification`) merges field by field, at any depth;
  other lists are positional, e.g. `m_Materials`, and stay field conflicts),
  `renumber` (run on theirs before merging: Unity numbers some new components in sequence, so
  both sides can add different objects under one fileID; found by testing in Unity; one pass,
  untouched lines are shared),
  `danglingRefs` (local `fileID` refs to missing objects;
  lines with `guid:` are external refs and ignored; `fileID: 0` is null).
  `strayChildren` (m_Children entries whose m_Father disagrees). Both checks only report what the
  merge introduced: anything already present in ours or theirs is left out.
- `src/Unity/Markers.hs`: `withMarkers` writes the result with git-style markers around each
  conflict that has two versions (`<<<<<<< us (conflict N)` / `=======` / `>>>>>>> them`): a field
  in place, an object deleted on one side as a block holding everything that goes with it (its
  deleted parts and what the other side added onto it), and the objects their side of a field
  needs in a block of the same number, so keeping either side of every block gives a whole scene.
  A broken reference whose target one side still has gets that side's object back in a block
  (from ours or theirs, `restoreGroups`). Objects with markers of their own are never moved.
  Returns each conflict's line and the conflicts a block settles. Clean objects are not split.
- `src/Unity/Report.hs`: `report (us, them) lines base ours theirs merged` turns conflicts into
  numbered entries using the branch names: the object's name (or script class), its line in the
  written file, the value before / on each branch (lines shared by all are hidden), and what to
  do; a broken reference names the branch that deleted its target and the conflict it comes from.
- `app/Main.hs`: CLI / git driver. Reads strictly (it overwrites `%A`) and byte for byte.
- `app/Install.hs`: `install` / `uninstall`: the driver in git config (local or global, with the
  binary's full path) and the patterns in `.gitattributes` or the user's attributes file.
  Line endings are handled here once: `\r` is stripped before parsing (`withoutCR`) and put back
  on every line if ours had it (`withCR`), so the merge code never sees `\r`.
- Memory: an object's body is one `ByteString` slice of the file as read (`objText`); `objBody`
  splits it into lines only when needed (objects both sides changed, the checks), and the result
  is written in pieces (`renderChunks`). A 2.2 MB scene merges in 0.02 s and 25 MB, a 207 MB one
  in 2.4 s and 1.4 GB (git's own line merge: 1.1 s, 1.8 GB). Build objects with `object`.
  The checks scan object bytes (`refsAfter`, `fieldRefs`) and only cut an object into lines
  when it has a suspect reference; ours and theirs are re-checked only for objects with a finding.
- `test/Spec.hs`: hspec + QuickCheck. The base/ours/theirs sample scene is inline at the end
  (`baseText`, `oursText`, `theirsText`); `test/fixtures/` is local scratch, ignored by git.

## Conventions

- Keep it simple: `ByteString` lines (`Data.ByteString.Char8`, `OverloadedStrings`) and
  `base`/`bytestring`/`containers`; no other dependency until a real need appears.
- Merge output order: ours' order, then what only theirs has (objects in a file, fields in an object).
- On conflict, write both versions between git-style markers (`Unity.Markers`) and report it;
  `mergeUnity` itself keeps "ours" there, so its result stays valid YAML for the checks and tests.
  Broken references and stray children have no two versions: report only.
- Safety first: `mergeUnity x x x == (x, [])` and "only one side changed gives that side" must hold
  for any input, including broken ones (repeated fileIDs or field names); the randomized tests in
  `test/Spec.hs` check this. `mergeKeyed` ranks repeated keys so nothing is ever dropped.
- Input that is not Unity YAML (first line not `%YAML`) is merged with `git merge-file`, exactly
  as git would without the driver, so a global install is safe in any repository. Files are read
  and written as bytes, so the locale git runs the driver with does not matter.
- Every new merge rule gets a test; prefer QuickCheck properties for generic rules and
  fixtures taken from real broken Unity merges for regressions.

## Roadmap

1. A replay script in the repo: run a local Unity project's past merges through the tool and
   compare with git's merge. Real scene files stay out of the repo (the user's choice); tests use
   small inline cases modelled on real problems instead.
