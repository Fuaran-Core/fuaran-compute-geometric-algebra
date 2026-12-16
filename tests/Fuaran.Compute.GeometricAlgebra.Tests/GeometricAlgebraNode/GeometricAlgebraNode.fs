/// Phase 727 — the node leg of the geometric algebra package: `GeometricAlgebraLaws.laws` at the seed and
/// count the .NET suite runs, then `geometric-algebra-laws.json` rendered under JavaScript; and since
/// Phase 731 its op algebra's: `GeometricAlgebraOpsLaws.laws` and `geometric-algebra-ops-laws.json`. Until
/// Phase 805 this ran inside the linear-algebra package's node leg, in the repository these packages were
/// cut from; it runs on its own here, over Fuaran.Compute.Elementary as its package's Fable sources.
///
///   dotnet fable GeometricAlgebraNode.fsproj -o <out>; node <out>/GeometricAlgebraNode.js
///
/// Prints each law's verdict, each document between `BEGIN` and `END` marker lines, and "geometric
/// algebra laws under node: held"; exits 0 when every law held, 1 otherwise. The suite compares the
/// documents with the committed files, so the vectors are held on this host byte for byte.
module Fuaran.Compute.Tests.GeometricAlgebraNode

#if FABLE_COMPILER
open Fable.Core
open Fuaran.Compute.GeometricAlgebra
open Fuaran.Compute.GeometricAlgebraOps
open Fuaran.Compute.Tests

/// Sets the exit code and lets node exit once stdout drains. `process.exit` would end the process at once,
/// and on a POSIX pipe stdout is written asynchronously, so a transcript longer than the pipe buffer loses its
/// tail — the "held" line first.
[<Emit("process.exitCode = $0")>]
let private exit (code: int) : unit = jsNative

let private failures =
    GeometricAlgebraLaws.laws 590 200 @ GeometricAlgebraOpsLaws.laws 590 200
    |> List.choose (fun (name, verdict) ->
        match verdict with
        | Ok() -> None
        | Error why -> Some(name + ": " + why))

for f in failures do
    printfn "FAILED %s" f

printfn "BEGIN %s" GeometricAlgebraVectors.fileName
printfn "%s" (GeometricAlgebraVectors.render ())
printfn "END %s" GeometricAlgebraVectors.fileName

printfn "BEGIN %s" GeometricAlgebraOpsVectors.fileName
printfn "%s" (GeometricAlgebraOpsVectors.render ())
printfn "END %s" GeometricAlgebraOpsVectors.fileName

printfn "geometric algebra laws under node: %s" (if List.isEmpty failures then "held" else "FAILED")
exit (if List.isEmpty failures then 0 else 1)
#endif
