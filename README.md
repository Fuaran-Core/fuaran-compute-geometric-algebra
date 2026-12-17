# Fuaran.Compute.GeometricAlgebra

A pinned conformal geometric algebra for F# and Fable: the multivector of `Cl(4,1)` over the null basis
`n0 e1 e2 e3 n∞` and its products; the point, the point pair, the line, the circle, the plane and the sphere as
blades; the rotor, the translator, the motor, the dilator and the reflection; and geometric transforms as a parametric
op algebra whose history rides an op stream. **Every function is written in one pinned order** — `+ − × ÷`,
comparisons, the correctly rounded square root and the pinned sine, cosine and arc tangent of
[`Fuaran.Compute.Elementary`](https://github.com/Fuaran-Core/fuaran-compute-math), with no fused multiply-add and no
host mathematics call — so its answers are the same bits on .NET, under Fable and in every host that transcribes it,
and a law-vector document per package holds those bits on .NET and under node.

FSharp.Core-only and Fable-clean, over `Fuaran.Compute.Elementary` and two packages of the
[Fuaran.Core](https://github.com/Fuaran-Core/fuaran-core) substrate. Apache-2.0.

These packages shipped from the [Fuaran.Core.Compute](https://github.com/Fuaran-Core/fuaran-core-compute) repository
through `0.53.0` (and its `0.54.0` draft), beside its dataframe packages, and are produced here from `0.55.0` on a
version line of their own. **The package ids and the namespaces are unchanged**: a consumer changes no `open` and no
reference, only the producer it restores from. Why they moved is [`D805.1`](docs/decisions/D0805.1.md).

## Packages

| Package | What it owns | Built over |
|---|---|---|
| **`Fuaran.Compute.GeometricAlgebra`** | a pinned conformal geometric algebra, `Cl(4,1)`, whose every convention is recorded before the code (`DECISIONS.md` D85, D86, D87, D88, D89): an opaque immutable `Multivector`, thirty-two coefficients over the null basis `n0 e1 e2 e3 n∞` in one published blade order (`Multivector.init` / `ofScalar` / `basis`, `coefficient` / `toArray` / `grade`); the sum, difference and scalar multiple, one rounded operation for each coefficient; `geometricProduct`, `outerProduct`, `leftContraction` (the one inner product), `scalarProduct` and `squaredNorm`, each one fold from `+0.0` over one table of 1,024 signed terms in one order, a rounded product and then a rounded sum, with no fused multiply-add and no term skipped on a coefficient's value, so every answer is the same bits on .NET, under Fable and in every host that ports it; `reverse`, `gradeInvolution`, `negate`, `dual` and `undual` as copies and exact negation; and the objects of Euclidean space as blades: `Point`, `PointPair`, `Line`, `Circle`, `Plane` and `Sphere`, typed records of their own coefficients, each built from its parameters and `through` its points, with `Blade.join`, `Blade.meet` and the meet within a span, the weights, centres, squared radii and a point pair's two points read back, the `kind` of a blade (a round that is real, tangent or imaginary, a flat, at infinity, zero), and a point's `power` against a sphere and a circle and `signedDistance` from a plane, each as a value and as a `side` under a threshold the caller passes on every call; and the versors: `Rotor`, `Translator`, `Motor`, `Dilator` and `Reflection`, each built from its parameters (an axis and an angle through the pinned `Elementary.sinCos`, a vector, a screw about a line, a centre and a factor through one root, a plane), applied to any object by the sandwich with its reverse, composed by one product, with `exp`, `log` through the pinned `Elementary.atan2` and `interpolate` for rotors and motors, an explicit `normalise`, and a similarity as a `Mat4` of `Fuaran.Compute.VectorAlgebra` both ways, a matrix that is no similarity refused by name with the measure that failed. A point, a direction and a vector, taken or answered, are that package's `Vec3`; a bivector is its three coefficients (compute#10, [`D1000010.1`](docs/decisions/D1000010.1.md)). Nothing throws on bad data: a refusal is a case of `GeometryRefusal`, or of `MatrixRefusal` for a matrix. There are no operators, nothing normalises unasked, and a multivector's equality is the float identity. `GeometricAlgebraOperations.exactness` classifies every operation and `GeometricAlgebraLaws.laws` is the law family: the algebra's identities hold bit for bit, or with the two zeros counted equal, on inputs whose arithmetic is exact, and are tested there and not proved; no host mathematics call but the correctly rounded root; and for the nine pairs of operand types the typed functions form most (a rotor with a rotor, a motor with a motor, a translator with a rotor, and a rotor, a translator or a motor applied to a point) the geometric product folds only the terms the two types carry, in the same order and to the same bits (D89; what was measured, and what was not, is under Benchmarks below) | `Fuaran.Compute.Elementary` (and its reference, `Fuaran.Compute.Solvers`), `Fuaran.Compute.VectorAlgebra` |
| **`Fuaran.Compute.GeometricAlgebraOps`** | geometric transforms as a parametric op algebra over a state of named objects (`DECISIONS.md` D85 item 9, D90): a `GeometricState` generic in the name, whose comparison and spelling the caller supplies (`Naming`), ordered by that comparison; seven `GeometricOp` cases, each carrying parameters and never a coefficient — `Add` an object from its parametric `Form` (a point; two points; a point and a direction; a centre, a radius and a normal; a normal and a distance; a centre and a radius), `Remove`, `Rotate` about an axis through a point, `Translate`, `Scale` about a centre, `Reflect` in a plane and `Screw`; `GeometricOps.apply` and `canApply`, total, the name read first and then the parameters through the algebra's constructor, every refusal named (`GeometricOpRefusal`: an unknown name, a name already present, the constructor's own refusal carried as it gave it, or an object that would hold a NaN) and the state left as it was; `applyAll`, which applies each op in turn and notes each refusal; `invert` (none for `Remove`, and none the state after the op would refuse); `compact`, which answers a run of translations, or of rotations and screws about one axis, as one op, and which nothing else calls; `encode` / `decode`, every float its IEEE-754 bit pattern; and `streamWitness`, so a history rides `Fuaran.Core.OpStream`. Replay builds every object and versor through the algebra's published constructors and applies it by its published `applyTo…`, and normalises nothing. `GeometricAlgebraOpsOperations.exactness` classifies every operation and `GeometricAlgebraOpsLaws.laws` is the law family | `Fuaran.Compute.GeometricAlgebra`, `Fuaran.Core.OpStream`, `Fuaran.Core.Wire` |
| **`Fuaran.Compute.GeometricAlgebra.Describe`** | a method card for every method the two packages above publish, in the published method card format (`method-card/v1`): what the method does, when it applies, its arguments, its refusals by name, how to read its answer, what must not be claimed from it, and every limit at which an answer or a refusal comes from an intermediate that overflowed, underflowed or was rounded away (compute#10, [`D1000010.1`](docs/decisions/D1000010.1.md)). Each card's identity, exactness and signature are derived from the package's exactness table and the compiled operation through `Fuaran.Compute.Describe`, and the roster law holds both ways: every published operation has exactly one card and every card names one. `GeometricCards.cards`, `card` and `document`, the canonical file committed at [`conformance/cards/geometric-algebra-cards.json`](conformance/cards/geometric-algebra-cards.json). .NET only: the derivation reads compiled metadata | `Fuaran.Compute.Describe`, `Fuaran.Compute.GeometricAlgebra`, `Fuaran.Compute.GeometricAlgebraOps` |

Dependency order, the order of the table and of `pack.ps1`: `GeometricAlgebra` → `GeometricAlgebraOps` →
`GeometricAlgebra.Describe`. **This table
is a derived roster, not a hand-kept list**: the suite holds its rows equal to the packable projects under `src/`. A
`DECISIONS.md` `D<n>` citation here and in the sources names the decision record of the Fuaran.Core.Compute
repository, where these packages' contracts were made ([`D805.1`](docs/decisions/D0805.1.md) item 4).

## What it stands on

`Fuaran.Compute.GeometricAlgebra` takes two packages: `Fuaran.Compute.Elementary`, for the pinned `sinCos` and
`atan2` a rotor, a screw and a logarithm are built from, which brings its own reference, `Fuaran.Compute.Solvers`;
and `Fuaran.Compute.VectorAlgebra`, whose `Vec3` and `Mat4` its public functions take and answer. It does not take
`Fuaran.Compute.LinearAlgebra`, and LinearAlgebra does not take it: a caller that wants a `Matrix` writes the `Mat4`
out with `Mat4.toArray` and reads it in column by column ([`D1000010.1`](docs/decisions/D1000010.1.md)).
`Fuaran.Compute.GeometricAlgebraOps` takes the algebra and two `Fuaran.Core` packages: `Fuaran.Core.Wire`, the
canonical text its codec writes, and `Fuaran.Core.OpStream`, whose witness it supplies.
`Fuaran.Compute.GeometricAlgebra.Describe` takes the two packages it describes and `Fuaran.Compute.Describe`, the
card, its derivation and the roster law, as published. Each is taken **by package**,
at one pin per producing repository (`FuaranComputeMathVersion` and `FuaranCoreVersion` in
[`Directory.Packages.props`](Directory.Packages.props)), and the `Compute boundary` tests refuse anything more — or
any reference that is not a public package. Nothing here references a dataframe package.

## Law vectors

Each package's answers over authored and drawn inputs are committed under [`conformance/laws/`](conformance/laws/) —
`geometric-algebra-laws.json` and `geometric-algebra-ops-laws.json`. The suite renders each document afresh on .NET
and, through the Fable compiler the tool manifest pins, under node, and compares both with the committed file byte for
byte; a host that ports a package certifies against the same file. The method cards are committed beside them, at
[`conformance/cards/geometric-algebra-cards.json`](conformance/cards/geometric-algebra-cards.json), with the
format's schemas pinned under [`conformance/cards/method-card-v1/`](conformance/cards/method-card-v1/).
`dotnet run --project tests/Fuaran.Compute.GeometricAlgebra.Tests -- --emit-laws` re-emits them all. What is proved and
what is only tested is the claims ladder, [`proofs.json`](proofs.json): every row is `tested`, and each family's suite
holds its row's cases to the tests word for word.

## Building and testing

Requirements: the .NET SDK pinned in [`global.json`](global.json), and node on `PATH`.

```powershell
./run.ps1            # restore tools, format, sweep, build, test
./verify.ps1         # format-check + publication sweep + build + tests (the gate)
./verify.ps1 -Configuration Release   # the gate in Release, as the publish workflow runs it
./pack.ps1           # the two packages into a local folder feed
```

The packages these stand on restore from nuget.org; `nuget.config` also names a local folder feed so a maintainer's
fresh pack shadows the released package at the same version.

## Benchmarks

`benchmarks/Fuaran.Compute.GeometricAlgebra.Benchmarks` is the timing program behind the specialised products
(Phase 730, `DECISIONS.md` D89): the general product on the operand shapes the typed functions form, the specialised
products beside it, and the typed functions that reach them, over one pinned sample. The same F# program runs on .NET
and, compiled by Fable, under node. The gate builds it and never runs it:

```powershell
dotnet run -c Release --project benchmarks/Fuaran.Compute.GeometricAlgebra.Benchmarks -- 11
pwsh benchmarks/Fuaran.Compute.GeometricAlgebra.Benchmarks/run-node.ps1 -Runs 11
```

The measurement D89 rests on was taken on one laptop, on .NET and under node, three runs a host, before these packages
were cut, and every figure is in
[`benchmarks/results/2026-11-24-i7-8650u-phase-730.md`](benchmarks/results/2026-11-24-i7-8650u-phase-730.md),
computed from the committed captures by the script beside it; the paths it names are the ones the program had then.
All nine pairs were kept by the margin D89 stated before measuring; one of them falls below that margin on .NET when
every committed run is pooled, and D89 says so. Not measured: another machine or runtime, allocation, a cold start, or
any host the answers are transcribed to.

## Releases

A `v*` tag runs [`.github/workflows/publish-packages.yml`](.github/workflows/publish-packages.yml),
which runs the gate in Release, packs every packable project under `src/` (the three in the table above)
with its snupkg of symbols, pushes them to nuget.org under **Trusted Publishing** — an OIDC exchange, no
API key — and then asks nuget.org for each of the three ids at the tagged version.
`Fuaran.Compute.GeometricAlgebra.Describe` is new at `0.56.0`, and its first push creates the id.
**The nuget.org trusted-publishing policy for THIS repository
(`Fuaran-Core/fuaran-compute-geometric-algebra`, workflow `publish-packages.yml`) must be registered by the package
owner before the first tag**; until it is, the run fails at the `NuGet/login` step. That failure
reads like an authentication problem and is the missing registration. A branch push publishes
nothing. [`docs/releases/`](docs/releases/README.md) records each version's changes by class, a file per change,
against the contract in [`STABILITY.md`](STABILITY.md).

## Decisions

Every decision made in this repository is a file of its own under [`docs/decisions/`](docs/decisions/), named for the
phase that made it and cited `D<phase>.<n>` ([`D805.1`](docs/decisions/D0805.1.md), the cut). The decisions these
packages were built under before it are the Fuaran.Core.Compute repository's, cited `DECISIONS.md` `D<n>`.

## License

Apache-2.0 — see [`LICENSE`](LICENSE) and [`NOTICE`](NOTICE).
