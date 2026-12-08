# strict-containers

Fully-strict versions of the standard Haskell containers: `HashMap`, `IntMap`,
`Map`, `Sequence` and `Vector`.

The "strict" variants in `containers` and `unordered-containers` only provide
strict *operations*. The underlying data type is shared with the lazy variant,
so every instance defined on it (`lens`, `binary`, `serialise`, …) is lazy.
This project defines separate data types with strict fields, so instances on
them are strict too. Switching is usually just a matter of changing imports,
e.g. `Data.Map.Strict` → `Data.Strict.Map`.

| Package | Contents |
|---|---|
| `strict-containers` | The containers, plus `binary` and `indexed-traversable` instances |
| `strict-containers-lens` | `lens` instances |
| `strict-containers-serialise` | `serialise` instances |
| `strict-containers-tests` | Tests checking that values are really forced |

## Building

```sh
git submodule update --init
cabal build all
cabal test all
```

## Regenerating from upstream

Most of the library code is **not hand-written**. It is copied from the
upstream packages, which are git submodules under `contrib/`, and then patched
to make the data types strict. The generated code lives in
`strict-containers/src/Data/Strict/*/Autogen/` and `strict-containers/tests/`.
Don't edit it directly. Put changes in `strict-containers/patches/*.patch`
instead.

All scripts are run from inside `strict-containers/`.

### Regenerate

```sh
cd strict-containers
./regen.sh
```

This:

1. checks out the upstream versions pinned in `regen.sh` (`ensure_checkout`
   lines) in the `contrib/` submodules;
2. copies the upstream modules into `Autogen/` and renames them
   (e.g. `Data.Map` → `Data.Strict.Map.Autogen`);
3. copies the upstream test suites into `tests/`;
4. rewrites the `-- DO NOT EDIT … AUTOGEN` blocks in
   `strict-containers.cabal`;
5. applies the patches in `patches/`.

Options: `NOPATCH=1 ./regen.sh` copies without patching. `CLEAN=1 ./regen.sh`
deletes the generated files.

### Edit a patch

This needs [quilt](https://savannah.nongnu.org/projects/quilt).

```sh
./edit-patch.sh Map.patch   # un-apply the patch and track its files with quilt
# ...edit the files under src/Data/Strict/Map/Autogen/...
./freeze-patch.sh           # write your changes back to patches/Map.patch
```

You can edit only one patch at a time.

### Update an upstream version

1. Bump the tag in the relevant `ensure_checkout` line of `regen.sh`.
2. Re-run `./regen.sh`. If the patches no longer apply, rebase them using the
   git-branch workflow described in the header comment of
   `update-patches-from-git.sh`. That workflow ends by running
   `./update-patches-from-git.sh <branch>` to rebuild the `.patch` files from
   commits.
3. Build and test. Then regenerate CI with `haskell-ci regenerate` if the
   supported GHC versions changed.
