namespace Fuaran.Compute.GeometricAlgebra.Describe

open Fuaran.Compute.Describe

/// The method cards of `Fuaran.Compute.GeometricAlgebra` and `Fuaran.Compute.GeometricAlgebraOps`
/// (compute#10, `D1000010.1`): one for every published operation of each, derived from its kernel and
/// checked by the roster law, so an operation with no card, a card for no operation, a repeated card and a
/// card that does not derive each fail when the package loads.
[<RequireQualifiedAccess>]
module GeometricCards =

    /// The two packages' kernels with their authored cards, in the order of the package graph.
    let internal sets: (Kernel * Authored list) list =
        [ GeometricKernels.algebra, AlgebraCards.authored
          GeometricKernels.ops, OpsCards.authored ]

    /// Every card, the algebra's first, each in its kernel's order.
    let cards: MethodCard list =
        match Roster.derive sets with
        | Ok cards -> cards
        | Error findings ->
            failwithf
                "the geometric cards break the roster law: %s"
                (findings |> List.map Roster.describe |> String.concat "; ")

    /// The card with this id, if there is one.
    let card (id: string) : MethodCard option =
        cards |> List.tryFind (fun c -> c.Identity.Id = id)

    /// Every card as one canonical document, the text `conformance/cards/geometric-algebra-cards.json` holds.
    let document: string = MethodCard.document cards
