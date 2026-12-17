## 0.56.0 — DRAFT

The slot opened by compute#10, the first change after `v0.55.0`, and a breaking one: the geometric algebra's
public functions take and answer the `Vec3` and `Mat4` of `Fuaran.Compute.VectorAlgebra`, and
`MatrixRefusal.NotSixteenEntries` is removed ([`D1000010.1`](../../decisions/D1000010.1.md)). One package joins the
two of `0.55.0`: `Fuaran.Compute.GeometricAlgebra.Describe`, the method cards of both. The packages take
`Fuaran.Compute.Elementary`, `Fuaran.Compute.VectorAlgebra` and `Fuaran.Compute.Describe` at `0.56.0`.
