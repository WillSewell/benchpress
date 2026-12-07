---
name: benchpress-maintenance
description: Maintain WillSewell/benchpress by updating Cabal dependency bounds, refreshing its nightly Stack snapshot, validating locally, and preparing or publishing Hackage releases. Use for Hackage dependency notifications and maintenance or release requests in this repository.
---

# Benchpress maintenance

Use `maintenance/` branches and local GPG signing for commits. Check the remote default branch and preserve unrelated local changes. If signing needs a passphrase, leave the tested changes staged and let the maintainer sign in their terminal.

A full update goes through a dependency PR, a release PR, and Hackage publication. Use draft PRs by default and leave merges to the maintainer. Honor narrower requests. Before resuming after a merge handoff, verify the PR's merge status on GitHub.

## Dependency update

1. Verify the notified version on [Hackage](https://hackage.haskell.org/). Update every affected stanza in `benchpress.cabal`, including the library and example when both declare the dependency. Preserve lower bounds and cap routine bound increases at the next second-component version. For example, `base-4.22.1.0` calls for `< 4.23`.
2. Use the latest published Stackage nightly in `stack.yaml` as the sole Stack configuration. Check the snapshot's compiler and package versions. [Stackage snapshots](https://www.stackage.org/snapshots) · [Snapshot definitions](https://github.com/commercialhaskell/stackage-snapshots)
3. Build with the notified dependency version. For `base`, use the version bundled with GHC. If nightly's GHC is too old, select a released GHC that bundles the target version with `compiler: ghc-<version>` and `compiler-check: match-exact`. For other dependencies, use a pinned `extra-deps` entry if the snapshot lacks the target version. Recheck pins and compiler overrides when changing the snapshot, and remove those the snapshot makes redundant. [GHC releases](https://www.haskell.org/ghc/)
4. Run `stack test --haddock --no-haddock-deps` locally to build the library and example and generate Haddock. Confirm the actual dependency version with `stack ls dependencies` and keep `tested-with` aligned with the compiler verified. Let Stack regenerate `stack.yaml.lock`. Validate locally without adding CI or a resolver matrix.
5. Open the dependency PR with the bounds, snapshot, resolved version, and local validation results. Bump the package version in the release PR.

## Release PR

After verifying the dependency PR merged, fetch and fast-forward the local default branch before creating the release branch. For a bounds-only update, increment the fourth component in `benchpress.cabal`. Use `v<version>` for the signed commit and draft release PR.

Repeat local validation and run `stack sdist`. Check the version in the archived `benchpress.cabal` and verify the license, `Setup.hs`, and library and example sources against the checkout. Leave the release PR for the maintainer to merge.

## Hackage publication

1. Confirm the release PR merged. Fetch, switch the main checkout to the default branch, and fast-forward it. If it has moved past the release, use a clean checkout of the merged release commit for tagging and uploading. Regenerate and inspect the source archive from that commit.
2. Check Hackage and the remote for the version and tag before publishing. Reuse an existing tag only if it points to the merged release commit. Verify an existing package against the release archive and stop if either differs. Create and push the matching `v<version>` tag if absent.
3. If the version is absent on Hackage, run `stack upload .` from the verified release checkout. If `HACKAGE_KEY` exists as a shell variable, export it in the upload shell so Stack can read it. Keep credentials out of output. If interactive authentication is needed, give the maintainer the exact directory and command to run locally.
4. Verify the public Hackage version and the remote tag. After an ambiguous upload failure, check Hackage before retrying. Report tag and publication status separately if either step is pending.
