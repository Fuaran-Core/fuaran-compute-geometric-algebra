/// The timing program of the geometric algebra (Phase 730; the measurement behind DECISIONS.md D89).
/// Written to be compiled by Fable and run under node, and runnable on .NET as well: FSharp.Core and the
/// package's own sources, timed with nothing but the wall clock, so the program means the same thing on
/// both hosts.
///
/// Usage: `node Program.js [runs]` once compiled (see run-node.ps1), or
/// `dotnet run -c Release --project benchmarks/Fuaran.Compute.GeometricAlgebra.Benchmarks -- [runs]`.
/// `runs` is the number of measured samples per case (default 10). A second argument
/// `geometric-algebra`, the family's name in the program it was carried from, is accepted and changes
/// nothing: it is the only family.
module Fuaran.Compute.GeometricAlgebra.Benchmarks.Program

[<EntryPoint>]
let main argv =
    let runs =
        match argv |> Array.tryHead with
        | Some a -> int a
        | None -> 10

    if runs < 1 then
        failwith "runs must be at least 1"

    match argv |> Array.tryItem 1 with
    | None
    | Some "geometric-algebra" -> GeometricAlgebraBench.run runs
    | Some other -> failwithf "unknown family %s: the only one is geometric-algebra" other

    0
