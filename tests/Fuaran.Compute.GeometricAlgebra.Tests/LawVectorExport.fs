namespace Fuaran.Compute.Tests

// ============================================================================
//  The export of the two packages' law vectors: each package's answers over
//  its authored inputs, rendered by the package's own vector module and written
//  to this repository's committed `conformance/laws/`, and the method cards of
//  both packages, written to `conformance/cards/` (compute#10). The suite compares each
//  committed file with a fresh rendering on .NET and under node; this module is
//  what `--emit-laws` writes when an answer is meant to move.
// ============================================================================

module LawVectorExport =

    open System.IO

    /// The family directory under the target. The directory name is the interface — hosts resolve
    /// `laws/` — so it is named once here.
    let familyDirName = "laws"

    let familyDir (corpusDir: string) : string = Path.Combine(corpusDir, familyDirName)

    /// Every law set this repository emits, as (path under `corpusDir`, rendered bytes) — the one
    /// list `write` walks, so a family added here cannot be rendered and then forgotten by the
    /// writer. Two sets: the geometric algebra package's answers over its authored and drawn inputs
    /// (Phase 727, with the conformal objects' since Phase 728 and the versors' since Phase 729), and
    /// its op algebra's (Phase 731).
    let emitted (corpusDir: string) : (string * string) list =
        [ Path.Combine(familyDir corpusDir, GeometricAlgebraVectors.fileName), GeometricAlgebraVectors.render ()
          Path.Combine(familyDir corpusDir, GeometricAlgebraOpsVectors.fileName), GeometricAlgebraOpsVectors.render ()
          // compute#10: the method cards of both packages, one canonical file (D1000010.1).
          Path.Combine(corpusDir, DescribeTests.cardsDirName, DescribeTests.cardsFileName),
          Fuaran.Compute.GeometricAlgebra.Describe.GeometricCards.document ]

    /// Write the vectors with LF endings, whatever the host platform — each file is byte-compared on
    /// .NET and under node, on three operating systems.
    /// The cards are refused, and nothing is written, when a card's definition moved and its version did
    /// not: a definition is a contract, and a new one is a new version.
    let write (corpusDir: string) : unit =
        let cards =
            Path.Combine(corpusDir, DescribeTests.cardsDirName, DescribeTests.cardsFileName)

        if File.Exists cards then
            match
                DescribeTests.unversioned
                    (File.ReadAllText cards)
                    Fuaran.Compute.GeometricAlgebra.Describe.GeometricCards.cards
            with
            | [] -> ()
            | moved -> failwithf "raise the version of each card whose definition moved: %s" (String.concat "; " moved)

        Directory.CreateDirectory(familyDir corpusDir) |> ignore
        Directory.CreateDirectory(Path.GetDirectoryName cards) |> ignore

        for path, text in emitted corpusDir do
            File.WriteAllText(path, text)
