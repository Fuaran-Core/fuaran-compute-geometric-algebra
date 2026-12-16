module Fuaran.Compute.Tests.GeometricAlgebraNodeTests

// ---------------------------------------------------------------------------
// Phase 727 and 731 — the node leg of both packages: the same laws and the same
// two documents under the JavaScript host, each document compared with the
// committed file byte for byte. In the repository these packages were cut from it
// ran inside the linear-algebra package's node leg; since Phase 805 it is its own,
// and it compiles Fuaran.Compute.Elementary from the fable/ sources of the package
// this repository pins.
// ---------------------------------------------------------------------------

open System
open System.Diagnostics
open System.IO
open Expecto
open Fuaran.Core

let private run (fileName: string) (arguments: string) (cwd: string) : int * string =
    let psi = ChildProcess.redirected fileName arguments
    psi.WorkingDirectory <- cwd
    use p = Process.Start psi
    let err = p.StandardError.ReadToEndAsync()
    let out = p.StandardOutput.ReadToEnd()
    p.WaitForExit()
    p.ExitCode, out + err.Result

[<Tests>]
let tests =
    testList
        "Fuaran.Compute.GeometricAlgebra under node"
        [
          // It needs the repository's own Fable and node on PATH, and fails rather than skips without
          // them, because the gate claims the leg.
          testCase "the laws hold and the vectors render byte for byte under node (Fable)"
          <| fun () ->
              let root = Snapshots.repoFile ""

              let project =
                  Path.Combine(
                      root,
                      "tests",
                      "Fuaran.Compute.GeometricAlgebra.Tests",
                      "GeometricAlgebraNode",
                      "GeometricAlgebraNode.fsproj"
                  )

              let key =
                  Convert
                      .ToHexString(Security.Cryptography.SHA256.HashData(Text.Encoding.UTF8.GetBytes root))
                      .Substring(0, 12)
                      .ToLowerInvariant()

              // Keyed on the checkout, so two checkouts never share a scratch directory, and mirroring the
              // repository's layout under it: the linked vector files land beside the output directory.
              let scratch = Path.Combine(Path.GetTempPath(), "fuaran-compute-ga-node-" + key)

              let out =
                  Path.Combine(scratch, "tests", "Fuaran.Compute.GeometricAlgebra.Tests", "GeometricAlgebraNode")

              if Directory.Exists scratch then
                  Directory.Delete(scratch, true)

              Directory.CreateDirectory out |> ignore

              try
                  let code, transcript =
                      run "dotnet" (sprintf "fable \"%s\" -o \"%s\" --noCache" project out) root

                  Expect.equal code 0 ("the Fable compile of the node leg failed:\n" + transcript)
                  File.WriteAllText(Path.Combine(scratch, "package.json"), "{ \"type\": \"module\" }")
                  let code, transcript = run "node" "GeometricAlgebraNode.js" out
                  Expect.equal code 0 ("the node leg's laws failed:\n" + transcript)

                  Expect.stringContains
                      transcript
                      "geometric algebra laws under node: held"
                      "the node leg ran to its end"

                  let lines = transcript.Replace("\r\n", "\n").Split('\n')

                  for fileName in [ GeometricAlgebraVectors.fileName; GeometricAlgebraOpsVectors.fileName ] do
                      let first = Array.findIndex (fun l -> l = "BEGIN " + fileName) lines
                      let last = Array.findIndex (fun l -> l = "END " + fileName) lines
                      // The document ends in a newline and `printfn` adds one more: drop that one.
                      let rendered = String.Join("\n", lines[first + 1 .. last - 2]) + "\n"

                      let committed =
                          File.ReadAllText(Snapshots.repoFile (Path.Combine("conformance", "laws", fileName)))

                      match CorpusFile.firstDifference committed rendered with
                      | None -> ()
                      | Some d ->
                          failtestf
                              "under node, %s differs at line %d:\n  committed: %A\n  node:      %A"
                              fileName
                              d.Line
                              d.Committed
                              d.Rendered
              finally
                  try
                      Directory.Delete(scratch, true)
                  with _ ->
                      () ]
