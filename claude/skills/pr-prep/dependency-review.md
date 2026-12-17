# Dependency review

Applies to every crate, module or package a change adds or upgrades, transitive ones included (diff the lockfile, not the manifest). Gather the evidence with commands rather than recall:

- crates.io API (`/api/v1/crates/<name>`, `/owners`, `/reverse_dependencies`), with a generic User-Agent; for Go, pkg.go.dev and the module's repository.
- RustSec advisory-db (`crates/<name>/`) or the Go vulnerability database (`govulncheck`).
- cargo-vet audits: Google (`google/rust-crate-audits`), Mozilla (`mozilla/supply-chain`), Bytecode Alliance (`bytecodealliance/wasmtime/supply-chain`).
- The source as fetched: count `unsafe` and asm, check for `build.rs` and proc macros.

## Criteria

1. **Necessity:** nothing already in the tree, the standard library, or a few lines of our own code does it. Crypto is never our own code.
2. **Licence:** MIT, Apache-2.0, or similarly permissive. Anything else needs Adrian's call.
3. **Provenance:** a reputable organisation or maintainer; more than one owner.
4. **Adoption:** wide use (downloads, reverse dependencies), so others find bugs first.
5. **Maturity:** the pinned version has been out a while; no recent yanks or churn in its line.
6. **Security history:** advisories patched in the pinned version, and handled well.
7. **Independent audits:** a cargo-vet record (or equivalent) for the pinned version or a near one.
8. **Attack surface:** `unsafe`, asm, build scripts and proc macros (code run at build time), transitive footprint; default features off where possible.
9. **Pinning:** the lockfiles (including Bazel's) pin checksums.

When two version lines or crates compete, compare them on the same criteria and recommend one.

## Output

A table, one row per crate: version, owners, advisories, audits, attack-surface notes, then a **verdict** (accept, accept with a condition, or reject) and its **justification** in one line, naming the criteria that decided it. End with an overall recommendation.
