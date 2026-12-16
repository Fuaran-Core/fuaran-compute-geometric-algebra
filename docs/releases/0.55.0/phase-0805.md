### The geometric algebra packages are produced by this repository, on their own version line (Phase 805, `D805.1`) — additive

**What changed.** `Fuaran.Compute.GeometricAlgebra` and `Fuaran.Compute.GeometricAlgebraOps` are built, tested and
packed here, carried from the Fuaran.Core.Compute repository with their history. Their public surface, their wire
bytes and their law vectors are the ones that repository's `0.54.0` draft carries, byte for byte: the files under
`conformance/laws/` were carried, not re-derived, and the baselines under `api/` and `api/wire/` record the same
surface and the same documents. Each package carries its XML documentation, its symbols as a snupkg, SourceLink and
its `fable/` sources, as it did there. `Fuaran.Compute.GeometricAlgebra` now takes `Fuaran.Compute.Elementary` as a
package from the pinned-numerics repository's releases, at `0.55.0`, where it took it as a project beside it.

**Why.** So that a breaking change to the dataframe layer no longer moves the version of the geometry, and a change
here no longer moves the dataframe's (`D805.1`).

**What a consumer must do.** Nothing in its code: the ids and the namespaces are unchanged. A consumer that pins these
packages at `0.55.0` or above restores them from this repository's releases, and `Fuaran.Compute.Elementary` and
`Fuaran.Compute.Solvers` at `0.55.0` or above from the pinned-numerics repository's; `0.54.0` and below remain the
previous producer's.
