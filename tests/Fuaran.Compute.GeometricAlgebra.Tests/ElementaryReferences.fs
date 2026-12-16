namespace Fuaran.Compute.Tests

// ============================================================================
//  Phase 805 — what the geometric algebra suites read of the law vectors of
//  Fuaran.Compute.Elementary, a package these sources take from the public
//  registry since this repository was cut: the float cell every vector
//  document renders a double through, and the correctly rounded answers of
//  three of its `*-not-correctly-rounded-*` vectors (DECISIONS.md D84 item 11),
//  at which the pinned sine, cosine and arc tangent are one unit from the
//  correctly rounded double. The vectors themselves, and the reference script
//  that computed these rows, stay with that package's own repository
//  (fuaran-compute-math: `conformance/laws/elementary-laws.json` and
//  `ElementaryVectors.references`); the rows here are copied from it unchanged.
//
//  Fable-clean: the node leg (GeometricAlgebraNode/) compiles this file.
// ============================================================================

open System

module ElementaryReferences =

    /// A float's cell: its bit pattern as sixteen lowercase hex digits, or `nan` for any NaN — the one
    /// NaN every function answers has a host-specific bit pattern (.NET's `Double.NaN` sets the sign
    /// bit, JavaScript's does not), so the pattern of a NaN is not compared.
    let hex (x: float) : string =
        if Double.IsNaN x then
            "nan"
        else
            let b = BitConverter.DoubleToInt64Bits x
            let digits = "0123456789abcdef"

            Array.init 16 (fun k -> string digits[int ((b >>> (4 * (15 - k))) &&& 0xFL)])
            |> String.concat ""

    /// The correctly rounded answer of each Elementary vector these suites compare with, as its bit
    /// pattern: exact rational arithmetic to beyond fifty digits, rounded once (Phase 725).
    let references: (string * string) list =
        [ "sin-not-correctly-rounded-below-quarter-pi", "3fe186e7a67bcd6f"
          "cos-not-correctly-rounded-reduced", "bfe92aa73e3a9049"
          "atan2-not-correctly-rounded-first-quadrant", "3fd2327bceb74b13" ]
