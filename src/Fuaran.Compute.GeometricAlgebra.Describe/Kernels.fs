namespace Fuaran.Compute.GeometricAlgebra.Describe

open Fuaran.Compute.Describe

/// The registries of the two packages this package describes: each package's exactness table, read as
/// data, with the assembly and namespace its modules are compiled into (compute#10).
[<RequireQualifiedAccess>]
module internal GeometricKernels =

    /// `Fuaran.Compute.GeometricAlgebra`, from `GeometricAlgebraOperations.exactness`.
    let algebra: Kernel =
        { Package = "Fuaran.Compute.GeometricAlgebra"
          Namespace = "Fuaran.Compute.GeometricAlgebra"
          Assembly = typeof<Fuaran.Compute.GeometricAlgebra.Point>.Assembly
          Operations =
            Fuaran.Compute.GeometricAlgebra.GeometricAlgebraOperations.exactness
            |> List.map (fun (op, e) ->
                op,
                match e with
                | Fuaran.Compute.GeometricAlgebra.GeometricAlgebraOperations.Exactness.Pinned -> Exactness.Pinned
                | Fuaran.Compute.GeometricAlgebra.GeometricAlgebraOperations.Exactness.HostRounded ->
                    Exactness.HostRounded) }

    /// `Fuaran.Compute.GeometricAlgebraOps`, from `GeometricAlgebraOpsOperations.exactness`.
    let ops: Kernel =
        { Package = "Fuaran.Compute.GeometricAlgebraOps"
          Namespace = "Fuaran.Compute.GeometricAlgebraOps"
          Assembly = typeof<Fuaran.Compute.GeometricAlgebraOps.Form>.Assembly
          Operations =
            Fuaran.Compute.GeometricAlgebraOps.GeometricAlgebraOpsOperations.exactness
            |> List.map (fun (op, e) ->
                op,
                match e with
                | Fuaran.Compute.GeometricAlgebraOps.GeometricAlgebraOpsOperations.Exactness.Pinned -> Exactness.Pinned
                | Fuaran.Compute.GeometricAlgebraOps.GeometricAlgebraOpsOperations.Exactness.HostRounded ->
                    Exactness.HostRounded) }
