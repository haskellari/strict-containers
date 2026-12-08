# Revision history for strict-containers-serialise

## 0.2.1 -- 2026-12-09

- Support strict-containers v0.2.1 and v0.2.2, which update to containers
  v0.7, unordered-containers v0.2.21.1 and vector v0.13.1.0.
- Support GHC 9.10, 9.12 and 9.14. Drop support for GHC < 8.10.
- Add an upper bound on strict-containers.

## 0.2 -- 2022-12-12

- Update to strict-containers v0.2, includes support for GHC 9.4. Drop support
  for GHC 8.2 (base < 4.11).

## 0.1 -- 2021-04-20

- Initial release, defining serialise instances for `Data.Strict.HashMap`,
  `Data.Strict.IntMap`, `Data.Strict.Map`, `Data.Strict.Sequence`, and
  `Data.Strict.Vector`.
