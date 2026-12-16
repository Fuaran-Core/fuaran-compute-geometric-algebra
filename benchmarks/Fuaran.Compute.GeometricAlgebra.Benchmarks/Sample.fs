/// The pinned sample generator and the bit-pattern cell the geometric algebra's timing program reads
/// (Phase 730). In the repository these packages were cut from they sit in the elementary functions'
/// timing program, which the geometric algebra's shared; Phase 805 carries the two pieces it reads,
/// unchanged.
module Fuaran.Compute.GeometricAlgebra.Benchmarks.Sample

open System

let private bits (x: float) : int64 = BitConverter.DoubleToInt64Bits x

/// A float's bit pattern as sixteen lowercase hex digits, or `nan` for any NaN.
let hex (x: float) : string =
    if Double.IsNaN x then
        "nan"
    else
        let b = bits x
        let digits = "0123456789abcdef"

        Array.init 16 (fun k -> string digits[int ((b >>> (4 * (15 - k))) &&& 0xFL)])
        |> String.concat ""

/// Park and Miller's minimal standard in float arithmetic, as `LinearAlgebraLaws` draws: exact on
/// every host.
type Draw(seed: int) =
    let mutable state =
        ((float seed % 2147483646.0) + 2147483646.0) % 2147483646.0 + 1.0

    member _.Next() : float =
        state <- (state * 48271.0) % 2147483647.0
        state

    /// A float in `[0, 1)`.
    member this.Unit() : float = this.Next() / 2147483647.0

    /// A float in `[lo, hi)`.
    member this.Range (lo: float) (hi: float) : float = lo + (hi - lo) * this.Unit()
