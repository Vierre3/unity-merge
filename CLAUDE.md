# unity-merge

A 3-way git merge driver for Unity YAML files (`.unity`, `.prefab`, `.asset`), in Haskell.
Git calls it as `unity-merge %O %A %B %P` (base, ours, theirs, path); it writes the
result into `%A` and exits 0 (clean), 1 (conflicts, listed on stderr) or 2 (bad input/usage).

Goal: fix Unity scenes that git's line-based merge silently breaks, and become an
open alternative to Unity's closed-source UnityYAMLMerge.

## Commands

- `stack build` / `stack test` / `stack install` (resolver lts-23.3, GHC 9.8.4)
- Edit `package.yaml`, not `unity-merge.cabal` (hpack regenerates it).

## Layout

- `src/Unity/Yaml.hs`: split a file into header + objects (`--- !u!<class> &<fileID>`),
  body kept as raw lines. `renderUnity . parseUnity` must give back the exact input.
- `src/Unity/Merge.hs`: `threeWay` (the core rule, generic over `Eq a => Maybe a`),
  `mergeUnity` (object-by-object merge), `danglingRefs` (local `fileID` refs to missing objects;
  lines with `guid:` are external refs and ignored; `fileID: 0` is null).
- `app/Main.hs`: CLI / git driver. Reads with strict `readFile'` because it overwrites `%A`.
- `test/Spec.hs`: hspec + QuickCheck. `test/fixtures/`: base/ours/theirs sample scene.

## Conventions

- Keep it simple: plain `String` and `base`/`containers` until a real need appears.
- Merge output order: ours' object order, then objects only theirs has.
- On conflict, keep "ours" for that object and report it; never write conflict markers
  into the YAML (Unity can't load them).
- Every new merge rule gets a test; prefer QuickCheck properties for generic rules and
  fixtures taken from real broken Unity merges for regressions.

## Roadmap

1. Field-level merge: parse object bodies as YAML trees so different fields of the same
   object merge cleanly (today that's a `BothChanged` conflict).
2. Merge lists like `m_Children` / `m_Component` as sets of fileIDs.
3. Real-world fixtures from broken merges in actual Unity projects.
4. Prefab instances (`stripped` objects, `m_Modifications`).
