# Revision history for strict-containers

## 0.2.2 -- 2026-12-09

- Update to unordered-containers v0.2.21.1, fixing HSEC-2026-0018: `fromList`,
  `fromListWith` and `fromListWithKey` could share a partially-built map
  between calls, so a result could contain elements from another call.
- New `HashMap` functions from unordered-containers v0.2.21: `lookupKey`,
  `differenceWithKey` and `disjoint`.
- Support building against containers v0.8 (the vendored code is still from
  containers v0.7).
- Support GHC 9.12 and 9.14.
- Drop support for GHC < 8.10, which unordered-containers v0.2.21.1 requires.
- `lookupKey` and `insertWith` on `HashMap` now always evaluate the key to
  WHNF, as the strict API promises.
- Build and run the upstream `HashMap` property tests.

## 0.2.1 -- 2024-08-05

- Update to containers v0.7, unordered-containers v0.2.20, vector
  v0.13.1.0. Includes support for GHC 9.10.

## 0.2 -- 2022-12-12

- Update to containers v0.6.6, unordered-containers v0.2.19.1, vector
  v0.13.0.0. Includes support for GHC 9.4.

## 0.1 -- 2021-04-20

- Initial release, defining strict versions of `Data.HashMap`, `Data.IntMap`,
  `Data.Map`, `Data.Sequence`, and `Data.Vector`.
