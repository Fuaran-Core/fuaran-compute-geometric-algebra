/// The boundary of this repository's packages, held from this side (Phase 805, carried from the
/// Fuaran.Core.Compute repository's own test of the same name, Phases 727, 729 and 731).
///
/// The three packages here stand on exactly five packages from outside, each taken by PACKAGE and never
/// by project: `Fuaran.Compute.Elementary` (the pinned sine, cosine and arc tangent a rotor, a screw and
/// a logarithm are built from) and `Fuaran.Compute.VectorAlgebra` (the `Vec3` and `Mat4` the public
/// functions take and answer, compute#10), taken by the algebra; `Fuaran.Core.Wire` and
/// `Fuaran.Core.OpStream` (the canonical codec and the stream witness), taken by the op package alone;
/// and `Fuaran.Compute.Describe` (the method card, its derivation and the roster law), taken by the
/// card package alone. Nothing here takes `Fuaran.Compute.LinearAlgebra`: a caller converts a `Mat4` to
/// its `Matrix` (D1000010.1). Anything more, the dataframe layer above all, is a design question for a
/// seam, not a line to add to a project file.
///
/// Two readings, because each misses what the other sees:
///
///   * the PROJECT FILES — every project under `src/`: its `PackageReference`s and its
///     `ProjectReference`s must name only its stated set;
///   * the BUILT ASSEMBLIES — each dll's assembly-reference table, read from its metadata (without
///     loading it). The compiler writes a reference there for every assembly a compiled construct
///     actually uses, so an `open` that resolved against an assembly arriving TRANSITIVELY shows up
///     here even though no project file names it.
module Fuaran.Compute.Tests.ComputeBoundaryTests

open System
open System.IO
open System.Reflection.Metadata
open System.Reflection.PortableExecutable
open System.Xml.Linq
open Expecto

let private algebra = "Fuaran.Compute.GeometricAlgebra"
let private ops = "Fuaran.Compute.GeometricAlgebraOps"
let private describe = "Fuaran.Compute.GeometricAlgebra.Describe"

/// The assemblies this repository produces, in the order of the package graph.
let compute: Set<string> =
    set
        [ // Phase 727: the conformal geometric algebra; since Phase 729 it takes Elementary.
          algebra
          // Phase 731: the geometric op algebra, above the algebra; it takes the op-stream and the wire,
          // and is the only package here that takes the op-stream.
          ops
          // compute#10: the method cards of both packages, above both; nothing here takes it.
          describe ]

/// What each project here may name: `(packages, projects)`. FSharp.Core is every project's.
/// (DECISIONS.md D85 item 9; the algebra referenced FSharp.Core alone until Phase 729 added Elementary.)
let allowed: Map<string, Set<string> * Set<string>> =
    Map.ofList
        [ algebra, (set [ "FSharp.Core"; "Fuaran.Compute.Elementary"; "Fuaran.Compute.VectorAlgebra" ], Set.empty)
          ops, (set [ "FSharp.Core"; "Fuaran.Core.OpStream"; "Fuaran.Core.Wire" ], set [ algebra ])
          describe, (set [ "FSharp.Core"; "Fuaran.Compute.Describe" ], set [ algebra; ops ]) ]

/// The `Fuaran.*` assemblies each built assembly may reference. Beside the packages its project names:
/// the solvers, Elementary's own reference, under the algebra; and `Fuaran.Core.Text`, the kernel the
/// wire and the op-stream stand on, and `Fuaran.Compute.VectorAlgebra`, whose `Vec3` the ops carry and
/// which arrives through the algebra, under the op package.
let allowedAssemblies: Map<string, Set<string>> =
    Map.ofList
        [ algebra,
          set
              [ "Fuaran.Compute.Elementary"
                "Fuaran.Compute.Solvers"
                "Fuaran.Compute.VectorAlgebra" ]
          ops,
          set
              [ algebra
                "Fuaran.Compute.VectorAlgebra"
                "Fuaran.Core.OpStream"
                "Fuaran.Core.Text"
                "Fuaran.Core.Wire" ]
          describe, set [ algebra; ops; "Fuaran.Compute.Describe" ] ]

// ---------------------------------------------------------------------------
//  the pure rules, so each has a go-red
// ---------------------------------------------------------------------------

/// A project's references that break the line: a package or a project outside its stated set, and
/// any project that is not one of this repository's. `(project, offending reference)` pairs.
let violations (projects: Map<string, string list * string list>) : (string * string) list =
    [ for KeyValue(name, (packages, projectRefs)) in projects do
          let packagesAllowed, projectsAllowed =
              Map.tryFind name allowed
              |> Option.defaultValue (set [ "FSharp.Core" ], Set.empty)

          for p in packages do
              if not (Set.contains p packagesAllowed) then
                  yield name, "package " + p

          for r in projectRefs do
              if not (Set.contains r projectsAllowed && Set.contains r compute) then
                  yield name, "project " + r ]

/// A built assembly's references into the Fuaran family outside its stated set.
let assemblyViolations (refs: Map<string, string list>) : (string * string) list =
    [ for KeyValue(name, rs) in refs do
          let ok = Map.tryFind name allowedAssemblies |> Option.defaultValue Set.empty

          for r in rs do
              if r.StartsWith("Fuaran.", StringComparison.Ordinal) && not (Set.contains r ok) then
                  yield name, r ]

// ---------------------------------------------------------------------------
//  reading the tree
// ---------------------------------------------------------------------------

let private srcDir () = Snapshots.repoFile "src"

/// The project file for an assembly name under `src/` — `.fsproj`, or `.csproj` should a C# project
/// return (the src/ roster check below then names it).
let private projectFileOf (name: string) : string option =
    [ ".fsproj"; ".csproj" ]
    |> List.map (fun ext -> Path.Combine(srcDir (), name, name + ext))
    |> List.tryFind File.Exists

/// The `PackageReference` ids and the `ProjectReference` targets (as assembly names) a project file
/// names — read as XML, so a name in a COMMENT is not read as a reference.
let private referencesOf (projectFile: string) : string list * string list =
    let elements = XDocument.Load(projectFile).Descendants() |> Seq.toList

    let includes (local: string) =
        elements
        |> List.filter (fun e -> e.Name.LocalName = local)
        |> List.choose (fun e ->
            match e.Attribute(XName.Get "Include") with
            | null -> None
            | a -> Some a.Value)

    includes "PackageReference",
    includes "ProjectReference"
    |> List.map (fun p -> Path.GetFileNameWithoutExtension(p.Replace('\\', '/')))

/// Every project under `src/`, with its references.
let private projectReferences () : Map<string, string list * string list> =
    Directory.GetDirectories(srcDir ())
    |> Array.choose (fun d ->
        let name = Path.GetFileName d
        projectFileOf name |> Option.map (fun p -> name, referencesOf p))
    |> Map.ofArray

/// The assembly-reference table of a built dll, read from the metadata so nothing is loaded.
let internal referencedAssemblies (dllPath: string) : string list =
    use stream = File.OpenRead dllPath
    use pe = new PEReader(stream)
    let md = pe.GetMetadataReader()

    [ for h in md.AssemblyReferences -> md.GetString((md.GetAssemblyReference h).Name) ]

/// The built dll for a package of this repository: the copy beside this suite (the suite references both),
/// otherwise the project's own build output (`PublicSurfaceTests.assemblyFor`, the surface gate's own
/// locator).
let private builtAssembly (name: string) : Result<string, string> =
    let local = Path.Combine(AppContext.BaseDirectory, name + ".dll")

    if File.Exists local then
        Ok local
    else
        match projectFileOf name with
        | None -> Error(sprintf "%s: no project under src/" name)
        | Some p ->
            PublicSurfaceTests.assemblyFor (Snapshots.repoFile "") (Path.GetRelativePath(Snapshots.repoFile "", p)) name

let private render (pairs: (string * string) list) : string =
    pairs |> List.map (fun (s, c) -> s + " -> " + c) |> String.concat "; "

[<Tests>]
let tests =
    testList
        "Compute boundary"
        [

          testCase "the project rule goes red on another package, a private package and a project reference"
          <| fun _ ->
              let clean =
                  Map.ofList
                      [ algebra, ([ "FSharp.Core"; "Fuaran.Compute.Elementary"; "Fuaran.Compute.VectorAlgebra" ], [])
                        ops, ([ "FSharp.Core"; "Fuaran.Core.OpStream"; "Fuaran.Core.Wire" ], [ algebra ])
                        describe, ([ "FSharp.Core"; "Fuaran.Compute.Describe" ], [ algebra; ops ]) ]

              Expect.isEmpty (violations clean) "a clean graph breaks nothing"

              for package in
                  [ "Fuaran.Core.Column"
                    "Fuaran.Core.Tree"
                    "Fuaran.Compute.DataFrame"
                    "Fuaran.Compute.LinearAlgebra"
                    "Fuaran.Compute.Describe"
                    "Acme.Internal" ] do
                  Expect.equal
                      (violations (clean |> Map.add algebra ([ "FSharp.Core"; package ], [])))
                      [ algebra, "package " + package ]
                      "a package outside the algebra's stated set is a violation, whatever it is"

              Expect.equal
                  (violations (clean |> Map.add algebra ([ "FSharp.Core"; "Fuaran.Core.OpStream" ], [])))
                  [ algebra, "package Fuaran.Core.OpStream" ]
                  "only the op package takes the op-stream"

              Expect.equal
                  (violations (clean |> Map.add algebra ([ "FSharp.Core" ], [ "Fuaran.Compute.Elementary" ])))
                  [ algebra, "project Fuaran.Compute.Elementary" ]
                  "Elementary taken by PROJECT is a violation: it is taken by package"

              Expect.equal
                  (violations (clean |> Map.add algebra ([ "FSharp.Core" ], [ ops ])))
                  [ algebra, "project " + ops ]
                  "the algebra under the op package is a violation"

              Expect.equal
                  (violations (
                      clean
                      |> Map.add ops ([ "FSharp.Core"; "Fuaran.Core.Wire" ], [ "Fuaran.Compute.DataFrame" ])
                  ))
                  [ ops, "project Fuaran.Compute.DataFrame" ]
                  "a project that is not one of this repository's is a violation"

              Expect.equal
                  (violations (clean |> Map.add algebra ([ "FSharp.Core" ], [ describe ])))
                  [ algebra, "project " + describe ]
                  "the card package under the algebra is a violation"

              Expect.equal
                  (violations (
                      clean
                      |> Map.add
                          describe
                          ([ "FSharp.Core"; "Fuaran.Compute.Describe"; "Fuaran.Compute.LinearAlgebra" ], [])
                  ))
                  [ describe, "package Fuaran.Compute.LinearAlgebra" ]
                  "the card package takes the card format alone"

          testCase "the assembly rule goes red on a transitive assembly and stays quiet on the rest"
          <| fun _ ->
              let refs =
                  Map.ofList
                      [ ops,
                        [ "System.Runtime"
                          "FSharp.Core"
                          algebra
                          "Fuaran.Core.Wire"
                          "Fuaran.Core.Column" ]
                        algebra, [ "FSharp.Core"; "Fuaran.Compute.Elementary"; "Fuaran.Compute.Solvers" ] ]

              Expect.equal
                  (assemblyViolations refs)
                  [ ops, "Fuaran.Core.Column" ]
                  "an assembly that arrives transitively is a violation once compiled code uses it"

          testCase "src/ holds exactly this repository's projects, each within its stated set"
          <| fun _ ->
              let projects = projectReferences ()

              Expect.equal
                  (projects |> Map.keys |> Set.ofSeq)
                  compute
                  "src/ holds exactly this repository's own projects"

              let found = violations projects

              Expect.isEmpty
                  found
                  (sprintf
                      "project(s) under src/ reference outside the line: %s. Elementary under the algebra, and the wire and the op-stream under the op package, taken by package; anything more is a seam to design, not a reference to add."
                      (render found))

          testCase "no built assembly references a Fuaran assembly outside its stated set"
          <| fun _ ->
              let refs =
                  compute
                  |> Set.toList
                  |> List.map (fun name ->
                      match builtAssembly name with
                      | Ok dll -> name, referencedAssemblies dll
                      | Error e -> failtestf "%s" e)
                  |> Map.ofList

              let found = assemblyViolations refs

              Expect.isEmpty
                  found
                  (sprintf
                      "built assembly(ies) reference a Fuaran assembly outside their stated set: %s. The compiler writes a reference for every assembly a compiled construct uses, so a type that arrived transitively lands here even though no project file names it."
                      (render found))

              // Not vacuous: each reads what it is built over.
              Expect.contains refs[algebra] "Fuaran.Compute.Elementary" "the algebra references Elementary"
              Expect.contains refs[ops] "Fuaran.Core.OpStream" "the op package references the op-stream"

          // Phase 727 (DECISIONS.md D85 item 9): the algebra package referenced FSharp.Core alone.
          // Since Phase 729 it references Elementary beside it, for `sinCos` and `atan2`, which brings
          // the solvers, Elementary's own reference; since Phase 805 by package; since compute#10
          // VectorAlgebra, whose `Vec3` and `Mat4` its public functions take and answer (D1000010.1). It
          // never takes a substrate package, so no tree, op-stream, ops, validator, column or wire
          // package, and never LinearAlgebra, the dataframe, the regression, the distributions or the op
          // package.
          testCase
              "the geometric algebra references Elementary, VectorAlgebra and the solvers alone, by project and by assembly"
          <| fun _ ->
              let projects = projectReferences ()

              Expect.equal
                  (Map.tryFind algebra allowedAssemblies)
                  (Some(
                      set
                          [ "Fuaran.Compute.Elementary"
                            "Fuaran.Compute.Solvers"
                            "Fuaran.Compute.VectorAlgebra" ]
                  ))
                  "the algebra is held to Elementary, VectorAlgebra and the solvers below them"

              Expect.equal
                  (Map.tryFind algebra projects
                   |> Option.map (fun (packages, refs) -> List.sort packages, refs))
                  (Some([ "FSharp.Core"; "Fuaran.Compute.Elementary"; "Fuaran.Compute.VectorAlgebra" ], []))
                  "the algebra's project names FSharp.Core, Elementary and VectorAlgebra, by package, and nothing else"

              let refs =
                  match builtAssembly algebra with
                  | Ok dll -> referencedAssemblies dll
                  | Error e -> failtestf "%s" e

              Expect.contains refs "FSharp.Core" "the algebra's assembly references FSharp.Core"

              Expect.contains refs "Fuaran.Compute.Elementary" "the algebra's assembly references Elementary"

              Expect.contains refs "Fuaran.Compute.VectorAlgebra" "the algebra's assembly references VectorAlgebra"

              Expect.isFalse
                  (List.contains "Fuaran.Compute.LinearAlgebra" refs)
                  "the algebra's assembly does not reference LinearAlgebra (D1000010.1)"

              Expect.isEmpty
                  (assemblyViolations (Map.ofList [ algebra, refs ]))
                  "the algebra's assembly references no Fuaran assembly but Elementary, VectorAlgebra and the solvers"

              // The rule reads the algebra: each reference the record rules out is a violation.
              let withProject (packages: string list) (projectRefs: string list) =
                  violations (Map.ofList [ algebra, (packages, projectRefs) ])

              Expect.isEmpty (withProject [ "FSharp.Core" ] []) "FSharp.Core alone breaks nothing"

              Expect.isEmpty
                  (withProject [ "FSharp.Core"; "Fuaran.Compute.Elementary" ] [])
                  "Elementary by package breaks nothing"

              for package in
                  [ "Fuaran.Core.Column"
                    "Fuaran.Core.Wire"
                    "Fuaran.Core.OpStream"
                    "Fuaran.Core.Tree" ] do
                  Expect.equal
                      (withProject [ "FSharp.Core"; package ] [])
                      [ algebra, "package " + package ]
                      "a substrate package under the algebra is a violation"

              for project in
                  [ "Fuaran.Compute.LinearAlgebra"
                    "Fuaran.Compute.DataFrame"
                    "Fuaran.Compute.GeometricAlgebraOps"
                    "Fuaran.Compute.Regression"
                    "Fuaran.Compute.Distributions" ] do
                  Expect.equal
                      (withProject [ "FSharp.Core" ] [ project ])
                      [ algebra, "project " + project ]
                      "a project of the compute family under the algebra is a violation"

              Expect.equal
                  (assemblyViolations (Map.ofList [ algebra, [ "FSharp.Core"; "Fuaran.Core.Column" ] ]))
                  [ algebra, "Fuaran.Core.Column" ]
                  "a Fuaran assembly referenced by the algebra is a violation"

          // Phase 731 (DECISIONS.md D85 item 9, D90): the op package references the algebra, the
          // op-stream, the wire and FSharp.Core, and it is the only geometric package that references the
          // op-stream — by project file and by built assembly. The algebra's own rule is the case above.
          testCase
              "the geometric op package takes the algebra, the op-stream and the wire, and only it takes the op-stream"
          <| fun _ ->
              let projects = projectReferences ()

              Expect.equal
                  (Map.tryFind ops projects
                   |> Option.map (fun (packages, refs) -> List.sort packages, refs))
                  (Some([ "FSharp.Core"; "Fuaran.Core.OpStream"; "Fuaran.Core.Wire" ], [ algebra ]))
                  "the op package's project names the algebra, the op-stream, the wire and FSharp.Core"

              Expect.isEmpty (violations (Map.ofList [ ops, projects[ops] ])) "the project rule admits it"

              let geometric =
                  projects
                  |> Map.filter (fun name _ -> name.StartsWith "Fuaran.Compute.Geometric")

              Expect.equal
                  (Map.count geometric)
                  3
                  "three geometric packages: the algebra, the op package and the card package"

              Expect.equal
                  (geometric
                   |> Map.filter (fun _ (packages, _) -> List.contains "Fuaran.Core.OpStream" packages)
                   |> Map.toList
                   |> List.map fst)
                  [ ops ]
                  "by project, only the op package takes the op-stream"

              let refs name =
                  match builtAssembly name with
                  | Ok dll -> referencedAssemblies dll
                  | Error e -> failtestf "%s" e

              let opsRefs = refs ops

              // EXACT, not "at least": the built assembly references these and nothing else. The four the
              // project names; `Fuaran.Core.Text`, the kernel the wire and the op-stream stand on, which the
              // compiler writes because a type the codec and the witness use is defined there;
              // `Fuaran.Compute.VectorAlgebra`, whose `Vec3` the ops carry (compute#10); and
              // `System.Runtime` and `netstandard`, the framework and FSharp.Core's own target, which every
              // assembly here references.
              let expected =
                  set
                      [ "FSharp.Core"
                        algebra
                        "Fuaran.Compute.VectorAlgebra"
                        "Fuaran.Core.OpStream"
                        "Fuaran.Core.Text"
                        "Fuaran.Core.Wire"
                        "System.Runtime"
                        "netstandard" ]

              let mismatch (actual: string list) =
                  let found = Set.ofList actual

                  Set.toList (Set.difference found expected)
                  @ Set.toList (Set.difference expected found)

              Expect.isEmpty (mismatch opsRefs) "the op package's assembly references exactly the stated set"

              // The rule reads the assembly: one more reference, or one fewer, is a mismatch.
              Expect.equal (mismatch ("Fuaran.Core.Column" :: opsRefs)) [ "Fuaran.Core.Column" ] "one more is red"

              Expect.equal
                  (mismatch (opsRefs |> List.filter (fun r -> r <> "Fuaran.Core.Wire")))
                  [ "Fuaran.Core.Wire" ]
                  "one fewer is red"

              Expect.isEmpty (assemblyViolations (Map.ofList [ ops, opsRefs ])) "the assembly rule admits it"

              Expect.isFalse
                  (List.contains "Fuaran.Core.OpStream" (refs algebra))
                  "by assembly, the algebra does not take the op-stream"

              Expect.isFalse (List.contains ops (refs algebra)) "by assembly, the algebra does not take the op package"

          // compute#10 (D1000010.1): the card package takes the published card format, by package, and the
          // two packages it describes, by project; nothing here takes it, and it takes nothing else.
          testCase "the card package takes the card format and the two packages it describes, and nothing takes it"
          <| fun _ ->
              let projects = projectReferences ()

              Expect.equal
                  (Map.tryFind describe projects
                   |> Option.map (fun (packages, refs) -> List.sort packages, List.sort refs))
                  (Some([ "FSharp.Core"; "Fuaran.Compute.Describe" ], [ algebra; ops ]))
                  "the card package's project names the card format by package and the two packages by project"

              Expect.isEmpty
                  (projects
                   |> Map.filter (fun _ (_, refs) -> List.contains describe refs)
                   |> Map.toList
                   |> List.map fst)
                  "no package here takes the card package"

              let refs =
                  match builtAssembly describe with
                  | Ok dll -> referencedAssemblies dll
                  | Error e -> failtestf "%s" e

              Expect.isEmpty (assemblyViolations (Map.ofList [ describe, refs ])) "the assembly rule admits it"
              Expect.contains refs "Fuaran.Compute.Describe" "the card package's assembly references the card format"

              Expect.equal
                  (assemblyViolations (Map.ofList [ describe, "Fuaran.Compute.LinearAlgebra" :: refs ]))
                  [ describe, "Fuaran.Compute.LinearAlgebra" ]
                  "another Fuaran assembly under the card package is a violation" ]
