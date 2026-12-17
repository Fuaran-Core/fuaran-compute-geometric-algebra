namespace Fuaran.Compute.Tests

// ---------------------------------------------------------------------------
// compute#10 — a method card for every published method of the geometric algebra and its op
// algebra (D1000010.1), in Fuaran.Compute.GeometricAlgebra.Describe.
//
// What this file holds, and why each property is there:
//
//   1. The cards meet the published format as DATA. `conformance/cards/method-card-v1/` is a copy of
//      the format's schemas, each file held to the digest `pin.json` records; every card validates
//      against the copy, and a malformed card is refused.
//   2. The format's rules a schema cannot state (§12.1): unique condition, table and argument names,
//      no reserved condition name, say templates whose slots name an argument or a table and that
//      carry no figure outside a slot.
//   3. The roster law over BOTH packages, both ways: every published operation has a card and every
//      card names a published operation, each direction with a failing case over the real kernels.
//   4. The exported file is byte-equal to `GeometricCards.document`, and a definition that moves
//      raises the card's version before the file may be rewritten.
//   5. Every limit a card states is pinned on both sides of it: an answer or a refusal that comes
//      from an intermediate that overflowed, underflowed or was rounded away is stated on the card,
//      and the size at which it starts is held here.
// ---------------------------------------------------------------------------

open System
open System.IO
open System.Text.Json
open System.Text.RegularExpressions

/// A JSON Schema validator for exactly the keywords the method card schemas use, so the suite validates
/// cards against the published schemas without a dependency on the format's library. The keyword check
/// below holds that no pinned schema uses a keyword outside `supported`: one this validator did not
/// implement would otherwise be ignored and read as a pass. Carried from the format's own suite
/// (`tests/Fuaran.MethodCards.Tests/JsonSchema.fs` at the pinned tag, Apache-2.0).
module internal CardSchema =

    let supported =
        set
            [ "$schema"
              "$id"
              "$ref"
              "$defs"
              "title"
              "description"
              "type"
              "properties"
              "required"
              "additionalProperties"
              "items"
              "enum"
              "const"
              "minimum"
              "maximum"
              "minLength"
              "minItems"
              "pattern"
              "oneOf" ]

    /// Every keyword a schema document uses, at any depth (the keys under `properties` and `$defs` are
    /// names, not keywords).
    let rec keywords (e: JsonElement) : Set<string> =
        match e.ValueKind with
        | JsonValueKind.Object ->
            e.EnumerateObject()
            |> Seq.fold
                (fun acc p ->
                    let inner =
                        match p.Name with
                        | "properties"
                        | "$defs" ->
                            p.Value.EnumerateObject()
                            |> Seq.fold (fun a q -> Set.union a (keywords q.Value)) Set.empty
                        | "enum"
                        | "const"
                        | "required" -> Set.empty
                        | _ -> keywords p.Value

                    Set.add p.Name (Set.union acc inner))
                Set.empty
        | JsonValueKind.Array -> e.EnumerateArray() |> Seq.fold (fun a x -> Set.union a (keywords x)) Set.empty
        | _ -> Set.empty

    /// The pinned schemas, keyed by file name.
    type Family = { Docs: Map<string, JsonElement> }

    let load (dir: string) : Family =
        { Docs =
            Directory.GetFiles(dir, "*.schema.json")
            |> Array.map (fun f -> Path.GetFileName f, JsonDocument.Parse(File.ReadAllText f).RootElement)
            |> Map.ofArray }

    let private resolve (family: Family) (currentFile: string) (reference: string) : string * JsonElement =
        let file, pointer =
            match reference.IndexOf '#' with
            | -1 -> reference, ""
            | 0 -> currentFile, reference.Substring 1
            | i -> reference.Substring(0, i), reference.Substring(i + 1)

        let doc =
            match Map.tryFind file family.Docs with
            | Some d -> d
            | None -> failwithf "unresolved $ref %s from %s" reference currentFile

        let target =
            pointer.Split('/', StringSplitOptions.RemoveEmptyEntries)
            |> Array.fold (fun (e: JsonElement) seg -> e.GetProperty seg) doc

        file, target

    let private isInteger (e: JsonElement) =
        e.ValueKind = JsonValueKind.Number
        && (let d = e.GetDouble() in Math.Floor d = d && not (Double.IsInfinity d))

    let private typeMatches (e: JsonElement) (t: string) =
        match t, e.ValueKind with
        | "object", JsonValueKind.Object
        | "array", JsonValueKind.Array
        | "string", JsonValueKind.String
        | "number", JsonValueKind.Number
        | "boolean", (JsonValueKind.True | JsonValueKind.False)
        | "null", JsonValueKind.Null -> true
        | "integer", _ -> isInteger e
        | _ -> false

    let rec private jsonEqual (a: JsonElement) (b: JsonElement) =
        match a.ValueKind, b.ValueKind with
        | JsonValueKind.Number, JsonValueKind.Number -> a.GetDouble() = b.GetDouble()
        | JsonValueKind.String, JsonValueKind.String -> a.GetString() = b.GetString()
        | JsonValueKind.True, JsonValueKind.True
        | JsonValueKind.False, JsonValueKind.False
        | JsonValueKind.Null, JsonValueKind.Null -> true
        | JsonValueKind.Array, JsonValueKind.Array ->
            let xs = Seq.toList (a.EnumerateArray())
            let ys = Seq.toList (b.EnumerateArray())
            xs.Length = ys.Length && List.forall2 jsonEqual xs ys
        | JsonValueKind.Object, JsonValueKind.Object ->
            let xs = a.EnumerateObject() |> Seq.map (fun p -> p.Name, p.Value) |> Map.ofSeq
            let ys = b.EnumerateObject() |> Seq.map (fun p -> p.Name, p.Value) |> Map.ofSeq

            Set.ofSeq xs.Keys = Set.ofSeq ys.Keys
            && xs |> Map.forall (fun k v -> jsonEqual v ys.[k])
        | _ -> false

    /// Every violation of `value` against `schema` (found in `file`), each with its path.
    let rec errors
        (family: Family)
        (file: string)
        (schema: JsonElement)
        (path: string)
        (value: JsonElement)
        : string list =
        let has (k: string) =
            let mutable v = Unchecked.defaultof<JsonElement>
            if schema.TryGetProperty(k, &v) then Some v else None

        [ match has "$ref" with
          | Some r ->
              let f, target = resolve family file (r.GetString())
              yield! errors family f target path value
          | None -> ()
          match has "type" with
          | Some t ->
              let types =
                  if t.ValueKind = JsonValueKind.Array then
                      [ for x in t.EnumerateArray() -> x.GetString() ]
                  else
                      [ t.GetString() ]

              if not (types |> List.exists (typeMatches value)) then
                  yield sprintf "%s: expected %s, found %A" path (String.Join("|", types)) value.ValueKind
          | None -> ()
          match has "const" with
          | Some c when not (jsonEqual c value) -> yield sprintf "%s: expected the constant %s" path (c.GetRawText())
          | _ -> ()
          match has "enum" with
          | Some e when not (e.EnumerateArray() |> Seq.exists (jsonEqual value)) ->
              yield sprintf "%s: %s is not in the enumeration" path (value.GetRawText())
          | _ -> ()
          if value.ValueKind = JsonValueKind.Number then
              match has "minimum" with
              | Some m when value.GetDouble() < m.GetDouble() -> yield sprintf "%s: below the minimum" path
              | _ -> ()

              match has "maximum" with
              | Some m when value.GetDouble() > m.GetDouble() -> yield sprintf "%s: above the maximum" path
              | _ -> ()
          if value.ValueKind = JsonValueKind.String then
              let s = value.GetString()

              match has "minLength" with
              | Some m when s.Length < m.GetInt32() -> yield sprintf "%s: shorter than %d" path (m.GetInt32())
              | _ -> ()

              // A schema's pattern is ECMA-262, where `$` ends the input; .NET's `$` also matches before a
              // final newline, so a closing `$` is read as `\z`.
              let ecma (p: string) =
                  if p.EndsWith "$" && not (p.EndsWith "\\$") then
                      p.Substring(0, p.Length - 1) + "\\z"
                  else
                      p

              match has "pattern" with
              | Some p when not (Regex.IsMatch(s, ecma (p.GetString()))) ->
                  yield sprintf "%s: '%s' does not match %s" path s (p.GetString())
              | _ -> ()
          if value.ValueKind = JsonValueKind.Array then
              let items = Seq.toList (value.EnumerateArray())

              match has "minItems" with
              | Some m when items.Length < m.GetInt32() -> yield sprintf "%s: fewer than %d items" path (m.GetInt32())
              | _ -> ()

              match has "items" with
              | Some s ->
                  yield!
                      items
                      |> List.mapi (fun i x -> errors family file s (sprintf "%s[%d]" path i) x)
                      |> List.concat
              | None -> ()
          if value.ValueKind = JsonValueKind.Object then
              let members =
                  value.EnumerateObject() |> Seq.map (fun p -> p.Name, p.Value) |> Seq.toList

              let props = has "properties"

              match has "required" with
              | Some r ->
                  for name in r.EnumerateArray() do
                      if not (members |> List.exists (fun (k, _) -> k = name.GetString())) then
                          yield sprintf "%s: '%s' is required" path (name.GetString())
              | None -> ()

              for k, v in members do
                  let declared =
                      match props with
                      | Some p ->
                          let mutable s = Unchecked.defaultof<JsonElement>
                          if p.TryGetProperty(k, &s) then Some s else None
                      | None -> None

                  match declared, has "additionalProperties" with
                  | Some s, _ -> yield! errors family file s (path + "." + k) v
                  | None, Some a when a.ValueKind = JsonValueKind.False ->
                      yield sprintf "%s: '%s' is not allowed" path k
                  | None, Some a when a.ValueKind = JsonValueKind.Object ->
                      yield! errors family file a (path + "." + k) v
                  | None, _ -> ()
          match has "oneOf" with
          | Some branches ->
              let passing =
                  branches.EnumerateArray()
                  |> Seq.filter (fun b -> List.isEmpty (errors family file b path value))
                  |> Seq.length

              if passing <> 1 then
                  yield sprintf "%s: matches %d of the oneOf branches, not exactly one" path passing
          | None -> () ]

    /// Validate a JSON text against a schema file of the family.
    let validate (family: Family) (schemaFile: string) (text: string) : string list =
        let value = JsonDocument.Parse(text).RootElement
        errors family schemaFile family.Docs.[schemaFile] "$" value


module DescribeTests =

    open Expecto
    open Fuaran.Compute.Describe
    open Fuaran.Compute.GeometricAlgebra
    open Fuaran.Compute.GeometricAlgebra.Describe

    /// The directory under `conformance/` the cards are exported to, and the exported file's name.
    [<Literal>]
    let cardsDirName = "cards"

    [<Literal>]
    let cardsFileName = "geometric-algebra-cards.json"

    let private cardsDir () =
        Path.Combine(OwnedConformance.root (), cardsDirName)

    let private schemaDir () =
        Path.Combine(cardsDir (), "method-card-v1")

    let private family = lazy (CardSchema.load (schemaDir ()))

    let private sha256 (bytes: byte[]) =
        Convert.ToHexString(Security.Cryptography.SHA256.HashData bytes).ToLowerInvariant()

    let private cards () = GeometricCards.cards

    // ── the format's rules a schema cannot state (§12.1) ──────────────────────────────────────────────

    let private reserved =
        set
            [ "Malformed"
              "CardInvalid"
              "UnknownArgument"
              "MissingArgument"
              "ArgumentMistyped"
              "ArgumentOutOfRange"
              "ArgumentNotAdmitted"
              "UnknownRole"
              "MissingRole"
              "RoleArity"
              "UnknownColumn"
              "RoleLevelNotAdmitted"
              "FragmentOverBudget"
              "EnvelopeInvalid" ]

    let private slot = Regex(@"\{([^{}]*)\}", RegexOptions.Compiled)

    let private duplicates (names: string list) =
        names |> List.countBy id |> List.filter (fun (_, n) -> n > 1) |> List.map fst

    /// Every breach of §12.1's rules in one card, each a line naming the card.
    let rules (card: MethodCard) : string list =
        let id = card.Identity.Id

        let conditions = card.Applicability.Preconditions @ card.Signature.Refusals
        let arguments = card.Signature.Parameters |> List.map _.Name
        let tables = card.Outputs.Tables |> List.map _.Name
        let diagnostics = card.Outputs.Diagnostics |> List.map _.Name
        let slots = Set.ofList (arguments @ tables @ diagnostics)

        [ for n in duplicates (conditions |> List.map _.Name) do
              yield sprintf "%s: the condition name %s is not unique" id n
          for c in conditions do
              if reserved.Contains c.Name then
                  yield sprintf "%s: the condition name %s is reserved" id c.Name
          for n in duplicates (tables @ diagnostics) do
              yield sprintf "%s: the output name %s is not unique" id n
          for n in duplicates arguments do
              yield sprintf "%s: the argument %s is not unique" id n
          for t in card.Interpretation.Say do
              for m in slot.Matches t do
                  if not (slots.Contains m.Groups.[1].Value) then
                      yield sprintf "%s: the say slot {%s} names no argument, diagnostic or table" id m.Groups.[1].Value

              if slot.Replace(t, "") |> Seq.exists Char.IsDigit then
                  yield sprintf "%s: the say template '%s' carries a figure outside a slot" id t
          match card.Identity.Determinism, card.Identity.Exactness with
          | Determinism.Pinned, Some Exactness.HostRounded ->
              yield sprintf "%s: the determinism claims more than the kernel's exactness" id
          | _ -> () ]

    // ── the version rule ─────────────────────────────────────────────────────────────────────────────

    /// `(id, version, definitionHash)` of each card in a cards document.
    let identities (document: string) : (string * string * string) list =
        use doc = JsonDocument.Parse document

        [ for c in doc.RootElement.GetProperty("cards").EnumerateArray() ->
              let i = c.GetProperty "identity"

              i.GetProperty("id").GetString(),
              i.GetProperty("version").GetString(),
              i.GetProperty("definitionHash").GetString() ]

    /// The cards whose definition moved while their version did not, between a committed document and
    /// the cards now derived. A definition is a contract: a new one is a new version.
    let unversioned (committed: string) (cards: MethodCard list) : string list =
        let before =
            identities committed |> List.map (fun (id, v, h) -> id, (v, h)) |> Map.ofList

        [ for c in cards do
              match Map.tryFind c.Identity.Id before with
              | Some(v, h) when h <> c.Identity.DefinitionHash && v = c.Identity.Version ->
                  yield sprintf "%s: its definition moved and its version %s did not" c.Identity.Id v
              | _ -> () ]

    // ── the limits the cards state ───────────────────────────────────────────────────────────────────

    let private vec (x: float, y: float, z: float) : Fuaran.Compute.VectorAlgebra.Vec3 =
        { Fuaran.Compute.VectorAlgebra.Vec3.X = x
          Y = y
          Z = z }

    let private get (r: Result<'a, GeometryRefusal>) : 'a =
        match r with
        | Ok x -> x
        | Error e -> failtestf "a limit case's fixture was refused: %A" e

    /// "answered", or the refusal's case name.
    let private outcome (r: Result<'a, 'e>) : string =
        match r with
        | Ok _ -> "answered"
        | Error e -> sprintf "%A" e

    let private bitsOf (x: float) = BitConverter.DoubleToInt64Bits x
    let private ofBits (b: int64) = BitConverter.Int64BitsToDouble b

    let private scaled (s: float) (m: Multivector) = Multivector.scale s m

    let private point () = get (Point.up (vec (1.0, 2.0, 3.0)))

    let private sphere () =
        get (Sphere.ofCentreRadius (vec (1.0, 2.0, 3.0)) 2.0)

    let private circle () =
        get (Circle.ofCentreRadiusNormal (vec (1.0, 2.0, 3.0)) 2.0 (vec (0.0, 0.0, 1.0)))

    let private plane () =
        get (Plane.ofNormalDistance (vec (1.0, 2.0, 2.0)) 3.0)

    let private line () =
        get (Line.ofPointDirection (vec (1.0, 2.0, 3.0)) (vec (0.0, 1.0, 1.0)))

    let private pair () =
        PointPair.through (get (Point.up (vec (1.0, 0.0, 0.0)))) (get (Point.up (vec (0.0, 1.0, 0.0))))

    let private rotor () =
        get (Rotor.ofAxisAngle (vec (0.0, 0.0, 1.0)) 1.0)

    let private translator () =
        get (Translator.ofVector (vec (1.0, 2.0, 3.0)))

    let private motor () =
        Motor.ofRotorTranslator (rotor ()) (translator ())

    let private dilator () =
        get (Dilator.ofCentreFactor (vec (1.0, 2.0, 3.0)) 2.0)

    let private reflection () =
        get (Reflection.ofNormalDistance (vec (1.0, 2.0, 2.0)) 1.0)

    let private ignored (r: Result<'a, GeometryRefusal>) = Result.map ignore r

    /// Every operation whose card states the quadratic divisor's range, each over a fixture scaled by `s`.
    let private quadratic: (string * (float -> Result<unit, GeometryRefusal>)) list =
        let pp s =
            PointPair.ofMultivector (scaled s (PointPair.toMultivector (pair ())))

        let ci s =
            Circle.ofMultivector (scaled s (Circle.toMultivector (circle ())))

        let sp s =
            Sphere.ofMultivector (scaled s (Sphere.toMultivector (sphere ())))

        let ln s =
            Line.ofMultivector (scaled s (Line.toMultivector (line ())))

        [ "Blade.inverse", (fun s -> Blade.inverse (scaled s (Multivector.basis 2)) |> ignored)
          "Blade.meetWithin",
          (fun s ->
              Blade.meetWithin
                  (scaled s (Multivector.basis 31))
                  (Line.toMultivector (line ()))
                  (Plane.toMultivector (plane ()))
              |> ignored)
          "PointPair.centre", (fun s -> PointPair.centre (pp s) |> ignored)
          "PointPair.squaredRadius", (fun s -> PointPair.squaredRadius (pp s) |> ignored)
          "PointPair.points", (fun s -> PointPair.points 0.0 (pp s) |> ignored)
          "PointPair.kind", (fun s -> PointPair.kind 0.0 (pp s) |> ignored)
          "Line.nearestPoint", (fun s -> Line.nearestPoint (ln s) |> ignored)
          "Circle.centre", (fun s -> Circle.centre (ci s) |> ignored)
          "Circle.squaredRadius", (fun s -> Circle.squaredRadius (ci s) |> ignored)
          "Circle.kind", (fun s -> Circle.kind 0.0 (ci s) |> ignored)
          "Plane.nearestPoint",
          (fun s ->
              Plane.nearestPoint (Plane.ofMultivector (scaled s (Plane.toMultivector (plane ()))))
              |> ignored)
          "Sphere.centre", (fun s -> Sphere.centre (sp s) |> ignored)
          "Sphere.squaredRadius", (fun s -> Sphere.squaredRadius (sp s) |> ignored)
          "Sphere.kind", (fun s -> Sphere.kind 0.0 (sp s) |> ignored)
          "Motor.ofLine", (fun s -> Motor.ofLine (ln s) 1.0 1.0 |> ignored)
          "Rotor.toMatrix",
          (fun s ->
              Rotor.toMatrix (Rotor.ofMultivector (scaled s (Rotor.toMultivector (rotor ()))))
              |> ignored)
          "Rotor.normalise",
          (fun s ->
              Rotor.normalise (Rotor.ofMultivector (scaled s (Rotor.toMultivector (rotor ()))))
              |> ignored)
          "Translator.toMatrix",
          (fun s ->
              Translator.toMatrix (Translator.ofMultivector (scaled s (Translator.toMultivector (translator ()))))
              |> ignored)
          "Translator.normalise",
          (fun s ->
              Translator.normalise (Translator.ofMultivector (scaled s (Translator.toMultivector (translator ()))))
              |> ignored)
          "Motor.toMatrix",
          (fun s ->
              Motor.toMatrix (Motor.ofMultivector (scaled s (Motor.toMultivector (motor ()))))
              |> ignored)
          "Motor.normalise",
          (fun s ->
              Motor.normalise (Motor.ofMultivector (scaled s (Motor.toMultivector (motor ()))))
              |> ignored)
          "Dilator.toMatrix",
          (fun s ->
              Dilator.toMatrix (Dilator.ofMultivector (scaled s (Dilator.toMultivector (dilator ()))))
              |> ignored)
          "Dilator.normalise",
          (fun s ->
              Dilator.normalise (Dilator.ofMultivector (scaled s (Dilator.toMultivector (dilator ()))))
              |> ignored)
          "Reflection.normalise",
          (fun s ->
              Reflection.normalise (Reflection.ofMultivector (scaled s (Reflection.toMultivector (reflection ()))))
              |> ignored) ]

    /// Every statistic and side, each over a point and an object both scaled by `w`.
    let private statistics: (string * (float -> Result<unit, GeometryRefusal>)) list =
        let p w =
            Point.ofMultivector (scaled w (Point.toMultivector (point ())))

        let s w =
            Sphere.ofMultivector (
                scaled w (Sphere.toMultivector (get (Sphere.ofCentreRadius (vec (0.0, 0.0, 0.0)) 1.0)))
            )

        let c w =
            Circle.ofMultivector (
                scaled
                    w
                    (Circle.toMultivector (
                        get (Circle.ofCentreRadiusNormal (vec (0.0, 0.0, 0.0)) 1.0 (vec (0.0, 0.0, 1.0)))
                    ))
            )

        let pl w =
            Plane.ofMultivector (
                scaled w (Plane.toMultivector (get (Plane.ofNormalDistance (vec (0.0, 0.0, 1.0)) 1.0)))
            )

        [ "Sphere.power", (fun w -> Sphere.power (p w) (s w) |> ignored)
          "Sphere.side", (fun w -> Sphere.side 0.0 (p w) (s w) |> ignored)
          "Plane.signedDistance", (fun w -> Plane.signedDistance (p w) (pl w) |> ignored)
          "Plane.side", (fun w -> Plane.side 0.0 (p w) (pl w) |> ignored)
          "Circle.power", (fun w -> Circle.power (p w) (c w) |> ignored)
          "Circle.side", (fun w -> Circle.side 0.0 (p w) (c w) |> ignored) ]

    /// The law vectors that pin a limit a card states, by id: the outcome each holds.
    let private lawPins =
        [ "Point.up-whose-square-overflows", "answered"
          "Point.up-whose-square-is-subnormal", "answered"
          "Point.coordinates-that-overflow", "answered"
          "Line.nearestPoint-whose-coordinate-overflows", "answered"
          "Line.meet-whose-nearest-point-overflows", "NonFiniteCoordinate"
          "Motor.ofLine-of-a-line-whose-nearest-point-overflows", "NonFiniteCoordinate"
          "Sphere.ofCentreRadius-squares-the-radius-first", "answered"
          "Sphere.ofCentreRadius-whose-arithmetic-overflows", "NotANumber"
          "Translator.ofVector-of-the-least-and-the-largest", "answered"
          "Rotor.exp-of-a-bivector-whose-norm-overflows", "NonFiniteBivector"
          "Motor.exp-of-a-bivector-whose-norm-overflows", "NonFiniteBivector"
          "Motor.ofMatrix-of-a-rotation-at-the-smallest-scale-it-reads", "answered"
          "Motor.ofMatrix-of-a-rotation-whose-squares-are-subnormal", "NotOrthogonal"
          "Motor.ofMatrix-of-a-rotation-whose-squares-underflow", "ZeroDivisor"
          "Motor.ofMatrix-of-a-rotation-at-the-largest-scale-it-reads", "answered"
          "Motor.ofMatrix-of-a-rotation-whose-squares-overflow", "NonFiniteDivisor"
          "Sphere.power-whose-weights-underflow", "ZeroDivisor"
          "Sphere.power-whose-weights-overflow", "NonFiniteDivisor"
          "Plane.signedDistance-whose-weights-underflow", "ZeroDivisor"
          "Plane.signedDistance-whose-weights-overflow", "NonFiniteDivisor" ]

    /// `id -> outcome` of every vector of the algebra's committed law file.
    let private lawOutcomes () : Map<string, string> =
        use doc =
            JsonDocument.Parse(
                File.ReadAllText(Path.Combine(OwnedConformance.root (), "laws", GeometricAlgebraVectors.fileName))
            )

        [ for v in doc.RootElement.GetProperty("vectors").EnumerateArray() ->
              let expected = v.GetProperty "expected"
              let mutable refused = Unchecked.defaultof<JsonElement>

              let outcome =
                  if
                      expected.ValueKind = JsonValueKind.Object
                      && expected.TryGetProperty("refused", &refused)
                  then
                      refused.GetString()
                  else
                      "answered"

              v.GetProperty("id").GetString(), outcome ]
        |> Map.ofList

    let private idOf (op: string) =
        if op.StartsWith "GeometricState." || op.StartsWith "GeometricOps." then
            Derive.id "Fuaran.Compute.GeometricAlgebraOps" op
        else
            Derive.id "Fuaran.Compute.GeometricAlgebra" op

    let private card (op: string) =
        match GeometricCards.card (idOf op) with
        | Some c -> c
        | None -> failtestf "no card for %s" op

    /// That the card of `op` states `text`, in its summary or a rule.
    let private stated (op: string) (text: string) =
        let c = card op

        Expect.isTrue
            (c.Meaning.Summary :: c.Interpretation.Rules
             |> List.exists (fun r -> r.Contains(text: string)))
            (sprintf "%s's card states %s" op text)

    // ── far from the origin (compute#10 review, D1000010.1 §3) ─────────────────────────────────────────

    /// Sixty-four directions spread over the unit sphere: the golden-angle spiral, the same on every run.
    let private farDraws = 64

    let private spiral (k: int) =
        let k = k % farDraws
        let z = 1.0 - 2.0 * (float k + 0.5) / float farDraws
        let r = sqrt (1.0 - z * z)
        let phi = float k * 2.399963229728653
        vec (r * cos phi, r * sin phi, z)

    let private dot (a: Fuaran.Compute.VectorAlgebra.Vec3) (b: Fuaran.Compute.VectorAlgebra.Vec3) =
        a.X * b.X + a.Y * b.Y + a.Z * b.Z

    let private minus (a: Fuaran.Compute.VectorAlgebra.Vec3) (b: Fuaran.Compute.VectorAlgebra.Vec3) =
        vec (a.X - b.X, a.Y - b.Y, a.Z - b.Z)

    let private along (c: Fuaran.Compute.VectorAlgebra.Vec3) (d: Fuaran.Compute.VectorAlgebra.Vec3) (r: float) =
        vec (c.X + r * d.X, c.Y + r * d.Y, c.Z + r * d.Z)

    let private unitOf (a: Fuaran.Compute.VectorAlgebra.Vec3) =
        let n = sqrt (dot a a)
        vec (a.X / n, a.Y / n, a.Z / n)

    let private cross (a: Fuaran.Compute.VectorAlgebra.Vec3) (b: Fuaran.Compute.VectorAlgebra.Vec3) =
        vec (a.Y * b.Z - a.Z * b.Y, a.Z * b.X - a.X * b.Z, a.X * b.Y - a.Y * b.X)

    /// One draw at a distance `d` from the origin: a centre and an orthonormal frame `e1`, `e2`, `n`.
    type private Far =
        { C: Fuaran.Compute.VectorAlgebra.Vec3
          E1: Fuaran.Compute.VectorAlgebra.Vec3
          E2: Fuaran.Compute.VectorAlgebra.Vec3
          N: Fuaran.Compute.VectorAlgebra.Vec3 }

    let private farAt (d: float) (k: int) : Far =
        let u = spiral k
        let n = spiral (k * 7 + 3)

        let h =
            if abs n.X <= abs n.Y && abs n.X <= abs n.Z then
                vec (1.0, 0.0, 0.0)
            elif abs n.Y <= abs n.Z then
                vec (0.0, 1.0, 0.0)
            else
                vec (0.0, 0.0, 1.0)

        let e1 = unitOf (cross n h)

        { C = vec (d * u.X, d * u.Y, d * u.Z)
          E1 = e1
          E2 = unitOf (cross n e1)
          N = n }

    /// The worst of `f` over every draw at distance `d`; a NaN counts as an infinity.
    let private worstAt (d: float) (f: Far -> float) =
        [ for k in 0 .. farDraws - 1 -> f (farAt d k) ]
        |> List.map (fun e -> if Double.IsNaN e then infinity else e)
        |> List.max

    let private upAt p = get (Point.up p)
    let private unitSphere (f: Far) = get (Sphere.ofCentreRadius f.C 1.0)

    let private unitCircle (f: Far) =
        get (Circle.ofCentreRadiusNormal f.C 1.0 f.N)

    /// The pair a line along the frame's normal meets the unit sphere in: built from a centre.
    let private unitPair (f: Far) =
        Line.meetSphere (get (Line.ofPointDirection f.C f.N)) (unitSphere f)

    let private offBy (want: float) (r: Result<float, GeometryRefusal>) = abs (get r - want)

    /// Each operation whose card states the loss of a round built from its centre, as the error in a unit
    /// round's squared radius (or power) at a draw.
    let private farRounds: (string * (Far -> float)) list =
        [ "Sphere.ofCentreRadius", (fun f -> offBy 1.0 (Sphere.squaredRadius (unitSphere f)))
          "Sphere.squaredRadius", (fun f -> offBy 1.0 (Sphere.squaredRadius (unitSphere f)))
          "Circle.ofCentreRadiusNormal", (fun f -> offBy 1.0 (Circle.squaredRadius (unitCircle f)))
          "Circle.squaredRadius", (fun f -> offBy 1.0 (Circle.squaredRadius (unitCircle f)))
          "Line.meetSphere", (fun f -> offBy 1.0 (PointPair.squaredRadius (unitPair f)))
          "PointPair.squaredRadius", (fun f -> offBy 1.0 (PointPair.squaredRadius (unitPair f)))
          "Sphere.meetPlane",
          (fun f ->
              let p = get (Plane.ofNormalDistance f.N (dot f.N f.C))
              offBy 1.0 (Circle.squaredRadius (Sphere.meetPlane (unitSphere f) p)))
          "Sphere.power", (fun f -> offBy 1.25 (Sphere.power (upAt (along f.C f.E1 1.5)) (unitSphere f)))
          "Circle.power", (fun f -> offBy 1.25 (Circle.power (upAt (along f.C f.E1 1.5)) (unitCircle f))) ]

    /// Each `applyTo…` of a round, as the error in its image's squared radius: every versor keeps the round
    /// at about its distance, and the dilator scales it by two about its centre.
    let private farApplications: (string * (Far -> float)) list =
        [ for v in [ "Rotor"; "Translator"; "Motor"; "Dilator"; "Reflection" ] do
              let want = if v = "Dilator" then 4.0 else 1.0

              let sphereImage, circleImage, pairImage =
                  match v with
                  | "Rotor" ->
                      let v (f: Far) = get (Rotor.ofAxisAngle f.E1 1.0)

                      (fun f -> Rotor.applyToSphere (v f) (unitSphere f) |> Sphere.squaredRadius),
                      (fun f -> Rotor.applyToCircle (v f) (unitCircle f) |> Circle.squaredRadius),
                      (fun f -> Rotor.applyToPointPair (v f) (unitPair f) |> PointPair.squaredRadius)
                  | "Translator" ->
                      let v (f: Far) = get (Translator.ofVector f.E1)

                      (fun f -> Translator.applyToSphere (v f) (unitSphere f) |> Sphere.squaredRadius),
                      (fun f -> Translator.applyToCircle (v f) (unitCircle f) |> Circle.squaredRadius),
                      (fun f -> Translator.applyToPointPair (v f) (unitPair f) |> PointPair.squaredRadius)
                  | "Motor" ->
                      let v (f: Far) =
                          get (Motor.ofScrew (vec (0.0, 0.0, 0.0)) f.E1 1.0 0.5)

                      (fun f -> Motor.applyToSphere (v f) (unitSphere f) |> Sphere.squaredRadius),
                      (fun f -> Motor.applyToCircle (v f) (unitCircle f) |> Circle.squaredRadius),
                      (fun f -> Motor.applyToPointPair (v f) (unitPair f) |> PointPair.squaredRadius)
                  | "Dilator" ->
                      let v (f: Far) = get (Dilator.ofCentreFactor f.C 2.0)

                      (fun f -> Dilator.applyToSphere (v f) (unitSphere f) |> Sphere.squaredRadius),
                      (fun f -> Dilator.applyToCircle (v f) (unitCircle f) |> Circle.squaredRadius),
                      (fun f -> Dilator.applyToPointPair (v f) (unitPair f) |> PointPair.squaredRadius)
                  | _ ->
                      let v (f: Far) =
                          get (Reflection.ofNormalDistance f.E1 0.0)

                      (fun f -> Reflection.applyToSphere (v f) (unitSphere f) |> Sphere.squaredRadius),
                      (fun f -> Reflection.applyToCircle (v f) (unitCircle f) |> Circle.squaredRadius),
                      (fun f -> Reflection.applyToPointPair (v f) (unitPair f) |> PointPair.squaredRadius)

              yield v + ".applyToSphere", (fun f -> offBy want (sphereImage f))
              yield v + ".applyToCircle", (fun f -> offBy want (circleImage f))
              yield v + ".applyToPointPair", (fun f -> offBy want (pairImage f)) ]

    let private mvOfPoint p = Point.toMultivector (upAt p)

    /// Each round formed as a product of points or of rounds, as the error in a unit round's squared
    /// radius: the points sit at distance one from the centre, along the frame.
    let private farProducts: (string * (Far -> float)) list =
        let pairThrough (f: Far) =
            PointPair.through (upAt (along f.C f.E1 1.0)) (upAt (along f.C f.E1 -1.0))

        let other (f: Far) =
            get (Sphere.ofCentreRadius (along f.C f.N 1.0) 1.0)

        [ "PointPair.through", (fun f -> offBy 1.0 (PointPair.squaredRadius (pairThrough f)))
          "Circle.through",
          (fun f ->
              Circle.through (upAt (along f.C f.E1 1.0)) (upAt (along f.C f.E2 1.0)) (upAt (along f.C f.E1 -1.0))
              |> Circle.squaredRadius
              |> offBy 1.0)
          "Sphere.through",
          (fun f ->
              Sphere.through
                  (upAt (along f.C f.E1 1.0))
                  (upAt (along f.C f.E2 1.0))
                  (upAt (along f.C f.N 1.0))
                  (upAt (along f.C f.E1 -1.0))
              |> Sphere.squaredRadius
              |> offBy 1.0)
          "Sphere.meet", (fun f -> offBy 0.75 (Circle.squaredRadius (Sphere.meet (unitSphere f) (other f))))
          "Blade.join",
          (fun f ->
              Blade.join (mvOfPoint (along f.C f.E1 1.0)) (mvOfPoint (along f.C f.E1 -1.0))
              |> PointPair.ofMultivector
              |> PointPair.squaredRadius
              |> offBy 1.0)
          "Blade.meet",
          (fun f ->
              Blade.meet (Sphere.toMultivector (unitSphere f)) (Sphere.toMultivector (other f))
              |> Circle.ofMultivector
              |> Circle.squaredRadius
              |> offBy 0.75)
          "Blade.meetWithin",
          (fun f ->
              Blade.meetWithin
                  (Multivector.basis 31)
                  (Sphere.toMultivector (unitSphere f))
                  (Sphere.toMultivector (other f))
              |> get
              |> Circle.ofMultivector
              |> Circle.squaredRadius
              |> offBy 0.75) ]

    /// The two flats built through points, as the furthest any defining point lies from them; and each
    /// built from its own parameters, which does not lose it.
    let private planeThroughOff (f: Far) =
        let p =
            Plane.through (upAt (along f.C f.E1 1.0)) (upAt (along f.C f.E2 1.0)) (upAt (along f.C f.E1 -1.0))

        [ along f.C f.E1 1.0
          along f.C f.E2 1.0
          along f.C f.E1 -1.0
          along f.C f.E2 -1.0
          f.C ]
        |> List.map (fun q -> abs (get (Plane.signedDistance (upAt q) p)))
        |> List.max

    let private offLine (l: Line) (f: Far) =
        let e = minus (get (Line.nearestPoint l)) f.C
        let w = unitOf (Line.direction l)
        let t = dot e w
        let r = minus e (vec (t * w.X, t * w.Y, t * w.Z))
        sqrt (dot r r)

    let private lineThroughOff (f: Far) =
        offLine (Line.through (upAt (along f.C f.E1 1.0)) (upAt (along f.C f.E1 -1.0))) f

    [<Tests>]
    let tests =
        testList
            "Method cards"
            [

              // ── 1. the format, met as data ──────────────────────────────────────────────────────────

              testCase
                  "the pinned schemas are the published files, byte for byte, and use only keywords the validator implements"
              <| fun _ ->
                  use pin =
                      JsonDocument.Parse(File.ReadAllText(Path.Combine(schemaDir (), "pin.json")))

                  let recorded =
                      [ for f in pin.RootElement.GetProperty("files").EnumerateArray() ->
                            f.GetProperty("file").GetString(), f.GetProperty("sha256").GetString() ]

                  let present =
                      Directory.GetFiles(schemaDir (), "*.schema.json")
                      |> Array.map Path.GetFileName
                      |> Set.ofArray

                  Expect.equal
                      (recorded |> List.map fst |> Set.ofList)
                      present
                      "pin.json names exactly the schema files present"

                  Expect.contains present "card.schema.json" "the card schema is pinned"

                  for file, digest in recorded do
                      Expect.equal
                          (sha256 (File.ReadAllBytes(Path.Combine(schemaDir (), file))))
                          digest
                          (sprintf
                              "%s is not the file pin.json records: re-pin from the format's tag, never edit the copy"
                              file)

                  for KeyValue(file, doc) in family.Value.Docs do
                      let outside = Set.difference (CardSchema.keywords doc) CardSchema.supported

                      Expect.isEmpty
                          outside
                          (sprintf "%s uses keywords the validator does not implement: %A" file outside)

              testCase "every card validates against the pinned card schema"
              <| fun _ ->
                  let failures =
                      [ for c in cards () do
                            match CardSchema.validate family.Value "card.schema.json" (MethodCard.toWire c) with
                            | [] -> ()
                            | es -> yield sprintf "%s: %s" c.Identity.Id (String.concat "; " es) ]

                  Expect.isEmpty
                      failures
                      (sprintf "every card is a well-formed method-card/v1 card: %s" (String.concat "\n" failures))
                  // Not vacuous: the validator reads every card.
                  Expect.equal (cards ()).Length 172 "one card per published operation of the two packages"

              testCase
                  "a string ending in a newline is refused by a pattern ending in a closing dollar, as ECMA-262 reads it"
              <| fun _ ->
                  let schema =
                      JsonDocument.Parse("""{ "type": "string", "pattern": "^[a-z]+$" }""").RootElement

                  let family: CardSchema.Family = { Docs = Map.ofList [ "s.schema.json", schema ] }

                  let check (text: string) =
                      CardSchema.validate family "s.schema.json" (JsonSerializer.Serialize text)

                  Expect.isEmpty (check "abc") "a plain match is admitted"
                  Expect.isNonEmpty (check "abc\n") "a final newline is no part of a match"
                  Expect.isNonEmpty (check "abc\ndef") "an inner newline is refused"

              testCase "a malformed card is refused"
              <| fun _ ->
                  let fixture = File.ReadAllText(Path.Combine(cardsDir (), "malformed-card.json"))

                  let es = CardSchema.validate family.Value "card.schema.json" fixture
                  Expect.isNonEmpty es "the malformed fixture is refused"

                  for expected in
                      [ "$.identity.id"
                        "$.identity.exactness"
                        "'outputs' is required"
                        "'notes' is not allowed" ] do
                      Expect.isTrue
                          (es |> List.exists (fun e -> e.Contains expected))
                          (sprintf "the refusal names %s; it said: %s" expected (String.concat "; " es))

                  // And a card the encoder writes, broken one member at a time.
                  let wire = MethodCard.toWire (card "Sphere.ofCentreRadius")

                  for broken, why in
                      [ wire.Replace("\"binding\":\"kernel\"", "\"binding\":\"plugin\""), "an unknown binding"
                        wire.Replace("\"family\":\"method-card/v1\"", "\"family\":\"method-card/v2\""), "another family"
                        wire.Replace("\"required\":true", "\"required\":\"yes\""), "a mistyped flag" ] do
                      Expect.notEqual broken wire (sprintf "the mutation (%s) changed the card" why)

                      Expect.isNonEmpty
                          (CardSchema.validate family.Value "card.schema.json" broken)
                          (sprintf "%s is refused" why)

              // ── 2. §12.1 ────────────────────────────────────────────────────────────────────────────

              testCase "every card keeps the format's rules a schema cannot state"
              <| fun _ ->
                  Expect.equal (cards () |> List.collect rules) [] "§12.1 holds on every card"

                  Expect.equal
                      (cards () |> List.map _.Identity.Id |> List.distinct |> List.length)
                      (cards ()).Length
                      "ids are unique"

                  Expect.equal
                      (cards () |> List.map _.Signature.ToolName |> List.distinct |> List.length)
                      (cards ()).Length
                      "tool names are unique"

                  for c in cards () do
                      Expect.isLessThanOrEqual
                          c.Signature.ToolName.Length
                          64
                          (sprintf "%s's tool name fits" c.Identity.Id)

              testCase "the rules go red on each breach"
              <| fun _ ->
                  let c = card "Plane.signedDistance"

                  let say (t: string) =
                      { c with
                          Interpretation = { c.Interpretation with Say = [ t ] } }

                  Expect.isNonEmpty (rules (say "The value is {nothing}.")) "a slot naming nothing"
                  Expect.isNonEmpty (rules (say "The value is above 2.")) "a figure outside a slot"
                  Expect.isEmpty (rules (say "The value is {result}.")) "a slot naming a table"

                  let refusal name =
                      Author.refusal name "it holds" "repair it"

                  let withRefusals rs =
                      { c with
                          Signature = { c.Signature with Refusals = rs } }

                  Expect.isNonEmpty
                      (rules (withRefusals [ refusal "Twice"; refusal "Twice" ]))
                      "a repeated condition name"

                  Expect.isNonEmpty (rules (withRefusals [ refusal "Malformed" ])) "a reserved condition name"

                  Expect.isNonEmpty
                      (rules
                          { c with
                              Identity =
                                  { c.Identity with
                                      Exactness = Some Exactness.HostRounded } })
                      "a pinned card over a host-rounded kernel"

              // ── 3. the roster law, over both packages ───────────────────────────────────────────────

              testCase "every published operation has one card and every card names a published operation"
              <| fun _ ->
                  Expect.isEmpty
                      (Roster.findings GeometricCards.sets |> List.map Roster.describe)
                      "the roster law holds over the two packages"

                  let published =
                      GeometricCards.sets
                      |> List.collect (fun (k, _) -> k.Operations |> List.map (fun (op, _) -> Derive.id k.Package op))

                  Expect.equal
                      (cards () |> List.map _.Identity.Id)
                      published
                      "one card per exactness row, in the order of the package graph and each table"

                  Expect.equal
                      (GeometricCards.sets |> List.map (fun (k, _) -> k.Package, k.Operations.Length))
                      [ "Fuaran.Compute.GeometricAlgebra", 160
                        "Fuaran.Compute.GeometricAlgebraOps", 12 ]
                      "both packages' tables are read"

              testCase "the roster law goes red on a published method with no card, in each package"
              <| fun _ ->
                  for (kernel, authored), dropped in
                      List.zip GeometricCards.sets [ "Motor.ofMatrix"; "GeometricOps.compact" ] do
                      let without = authored |> List.filter (fun a -> a.Operation <> dropped)
                      Expect.equal without.Length (authored.Length - 1) (sprintf "%s's card is dropped" dropped)

                      Expect.equal
                          (Roster.findings [ kernel, without ])
                          [ RosterFinding.Uncarded(kernel.Package, dropped) ]
                          (sprintf "the uncarded %s is named" dropped)

                      Expect.isError (Roster.derive [ kernel, without ]) "no card set derives"

              testCase
                  "the roster law goes red on a card for no published method, and on a repeated card, in each package"
              <| fun _ ->
                  for (kernel, authored), (orphan, repeated) in
                      List.zip
                          GeometricCards.sets
                          [ ("Motor.ofMatrixArray", "Point.up")
                            ("GeometricOps.applyEach", "GeometricOps.apply") ] do
                      let template = authored |> List.find (fun a -> a.Operation = repeated)

                      Expect.equal
                          (Roster.findings [ kernel, authored @ [ { template with Operation = orphan } ] ])
                          [ RosterFinding.Unpublished(kernel.Package, orphan) ]
                          (sprintf "the card for no method, %s, is named" orphan)

                      Expect.isError
                          (Roster.derive [ kernel, authored @ [ { template with Operation = orphan } ] ])
                          "no card set derives"

                      Expect.equal
                          (Roster.findings [ kernel, authored @ [ template ] ])
                          [ RosterFinding.Repeated(kernel.Package, repeated) ]
                          (sprintf "the repeated card %s is named" repeated)

              testCase "a card that claims an argument its operation does not have is refused"
              <| fun _ ->
                  let kernel, authored = GeometricCards.sets |> List.head
                  let up = authored |> List.find (fun a -> a.Operation = "Point.up")

                  Expect.isOk (Derive.card kernel up) "the card as written derives"

                  Expect.isError
                      (Derive.card
                          kernel
                          { up with
                              Arguments = [ Author.host "point" "the Euclidean point, a Vec3" ] })
                      "an argument named for no parameter is refused"

                  Expect.isError
                      (Derive.card
                          kernel
                          { up with
                              Arguments = [ Author.call "x" "the Euclidean point" ] })
                      "a Vec3, which a call cannot carry, is refused as a call argument"

              // ── 4. the exported file, and the version rule ──────────────────────────────────────────

              testCase "the exported cards are the bytes the cards write"
              <| fun _ ->
                  let path = Path.Combine(cardsDir (), cardsFileName)

                  Expect.isTrue
                      (File.Exists path)
                      (sprintf
                          "%s is missing: run `dotnet run --project tests/Fuaran.Compute.GeometricAlgebra.Tests -- --emit-laws`"
                          path)

                  Expect.equal
                      (File.ReadAllText path)
                      GeometricCards.document
                      "the committed cards are not what the cards write: run `dotnet run --project tests/Fuaran.Compute.GeometricAlgebra.Tests -- --emit-laws`"

                  Expect.equal
                      (cards () |> List.map MethodCard.hash)
                      (cards ()
                       |> List.map (fun c -> "sha256:" + sha256 (Text.Encoding.UTF8.GetBytes(MethodCard.toWire c))))
                      "a card's hash is SHA-256 over its canonical text"

                  Expect.isEmpty
                      (unversioned (File.ReadAllText path) (cards ()))
                      "no definition moved without a version"

              testCase "the version rule goes red on a definition that moved under the same version"
              <| fun _ ->
                  let up = card "Point.up"
                  let committed = MethodCard.document [ up ]

                  let moved =
                      { up with
                          Identity =
                              { up.Identity with
                                  DefinitionHash = "sha256:" + String('1', 64) } }

                  Expect.isNonEmpty (unversioned committed [ moved ]) "a moved definition under the same version"

                  Expect.isEmpty
                      (unversioned
                          committed
                          [ { moved with
                                Identity =
                                    { moved.Identity with
                                        Version = "2.0.0" } } ])
                      "a moved definition under a new version"

                  Expect.isEmpty (unversioned committed [ up ]) "an unmoved definition"

              // ── 5. every limit a card states, pinned on both sides ──────────────────────────────────

              testCase "the quadratic divisor's range, on every card that states it"
              <| fun _ ->
                  let statement = "The divisor is quadratic in the operand's coefficients."

                  for op, f in quadratic do
                      stated op statement

                      for s, expected in
                          [ 1e-150, "answered"
                            1e-160, "answered"
                            1e-163, "ZeroDivisor"
                            1e153, "answered"
                            1e155, "NonFiniteDivisor" ] do
                          Expect.equal (outcome (f s)) expected (sprintf "%s at a scale of %g" op s)

                  Expect.equal
                      (cards ()
                       |> List.filter (fun c -> c.Interpretation.Rules |> List.exists (fun r -> r.Contains statement))
                       |> List.map _.Identity.Id
                       |> Set.ofList)
                      (quadratic |> List.map (fst >> idOf) |> Set.ofList)
                      "every card that states the range is pinned here"

                  // Subnormal: answered, and the accuracy is lost; above it, answered accurately.
                  let inverse s =
                      Blade.inverse (scaled s (Multivector.basis 2))
                      |> get
                      |> Multivector.coefficient 2

                  Expect.floatClose Accuracy.veryHigh (inverse 1e-150) 1e150 "accurate at 1e-150"
                  Expect.isGreaterThan (abs (inverse 1e-160 / 1e160 - 1.0)) 1e-6 "accuracy lost at 1e-160"

              testCase "the weight check of a point's statistic, on every card that states it"
              <| fun _ ->
                  let statement = "that product is formed once as a check"

                  for op, f in statistics do
                      stated op statement

                      let pins =
                          if op.StartsWith "Circle." then
                              [ 1e-105, "answered"
                                1e-110, "ZeroDivisor"
                                1e100, "answered"
                                1e105, "NonFiniteDivisor" ]
                          else
                              [ 1e-160, "answered"
                                1e-163, "ZeroDivisor"
                                1e150, "answered"
                                1e155, "NonFiniteDivisor" ]

                      for w, expected in pins do
                          Expect.equal (outcome (f w)) expected (sprintf "%s at a weight of %g" op w)

                  Expect.equal
                      (cards ()
                       |> List.filter (fun c -> c.Interpretation.Rules |> List.exists (fun r -> r.Contains statement))
                       |> List.map _.Identity.Id
                       |> Set.ofList)
                      (statistics |> List.map (fst >> idOf) |> Set.ofList)
                      "every card that states the check is pinned here"

                  stated "Circle.power" "1.4e-108"
                  stated "Sphere.power" "1.6e-162"

                  // Within the check, the numerator can be subnormal and the answer loses accuracy.
                  let power w =
                      let p = Point.ofMultivector (scaled w (Point.toMultivector (point ())))

                      let c =
                          Circle.ofMultivector (
                              scaled
                                  w
                                  (Circle.toMultivector (
                                      get (Circle.ofCentreRadiusNormal (vec (0.0, 0.0, 0.0)) 1.0 (vec (0.0, 0.0, 1.0)))
                                  ))
                          )

                      Circle.power p c |> get

                  Expect.equal (power 1.0) 13.0 "the power at weight one"
                  Expect.floatClose Accuracy.veryHigh (power 1e-100) 13.0 "accurate at 1e-100"
                  Expect.isGreaterThan (abs (power 1e-105 - 13.0)) 1e-9 "accuracy lost at 1e-105"

              testCase "the squared length of Point.up, and the halving of Translator.ofVector"
              <| fun _ ->
                  let nInf x =
                      (get (Point.up (vec (x, 0.0, 0.0)))).NInf

                  let leastNormal = 2.2250738585072014e-308

                  stated "Point.up" "about 1.34e154"
                  Expect.isTrue (Double.IsFinite(nInf 1.3e154)) "finite below the overflow"
                  Expect.equal (nInf 1.35e154) Double.PositiveInfinity "an infinity above it, answered"
                  Expect.isGreaterThanOrEqual (nInf 1e-150) leastNormal "normal above 1.5e-154"
                  Expect.isTrue (nInf 1e-154 > 0.0 && nInf 1e-154 < leastNormal) "subnormal below it"
                  Expect.equal (bitsOf (nInf 1e-163)) 0L "zero below 1.6e-162"

                  let half (b: int64) =
                      get (Translator.ofVector (vec (ofBits b, 0.0, 0.0)))
                      |> Translator.toMultivector
                      |> Multivector.coefficient 12
                      |> bitsOf

                  stated "Translator.ofVector" "whose last bit is set"

                  Expect.equal
                      (half 0x0010000000000000L)
                      (bitsOf -(ofBits 0x0008000000000000L))
                      "the least normal halves exactly"

                  Expect.equal (half 4L) (bitsOf -(ofBits 2L)) "an even subnormal halves exactly"
                  Expect.equal (half 3L) (bitsOf -(ofBits 2L)) "an odd subnormal's half is rounded to even"
                  Expect.equal (half 1L) (bitsOf -0.0) "the least subnormal's half is zero"

              testCase "the overflow of Sphere.ofCentreRadius, and of the norms the cards state"
              <| fun _ ->
                  let ninf c r =
                      Sphere.ofCentreRadius (vec (c, 0.0, 0.0)) r
                      |> Result.map (fun s -> Sphere.toMultivector s |> Multivector.toArray)

                  stated "Sphere.ofCentreRadius" "about 1.34e154"
                  Expect.isTrue (ninf 0.0 1.3e154 |> get |> Array.forall Double.IsFinite) "a radius below the overflow"

                  Expect.isTrue
                      (ninf 0.0 1.35e154 |> get |> Array.exists Double.IsInfinity)
                      "a radius above it: an infinite coefficient, answered"

                  Expect.equal (outcome (ninf 1.3e154 1.3e154)) "answered" "a centre and a radius below it"
                  Expect.equal (outcome (ninf 1.35e154 1.35e154)) "NotANumber" "both above it cancel"

                  stated "Rotor.exp" "about 1.3e308"

                  for b, expected in [ 1e308, "answered"; 1.5e308, "NonFiniteBivector" ] do
                      Expect.equal (outcome (Rotor.exp (b, b, 0.0))) expected (sprintf "Rotor.exp at %g" b)

                      Expect.equal
                          (outcome (Motor.exp (b, b, 0.0) (vec (1.0, 0.0, 0.0))))
                          expected
                          (sprintf "Motor.exp at %g" b)

                  let filled x = Multivector.init (fun _ -> x)

                  for op, weight in
                      [ "Line.weight", (fun x -> Line.weight (Line.ofMultivector (filled x)))
                        "Plane.weight", (fun x -> Plane.weight (Plane.ofMultivector (filled x)))
                        "Circle.weight", (fun x -> Circle.weight (Circle.ofMultivector (filled x)))
                        "PointPair.weight", (fun x -> PointPair.weight (PointPair.ofMultivector (filled x))) ] do
                      stated op "a norm beyond the largest double is an infinity"
                      Expect.isTrue (Double.IsFinite(weight 1e307)) (sprintf "%s is finite below the overflow" op)
                      Expect.equal (weight 1.5e308) Double.PositiveInfinity (sprintf "%s overflows to an infinity" op)
                      Expect.isGreaterThan (weight 1e-300) 0.0 (sprintf "%s's squares do not underflow" op)

              testCase "the coplanar meet of Line.meet, limited as Line.nearestPoint is"
              <| fun _ ->
                  let axis = get (Line.ofPointDirection (vec (0.0, 0.0, 0.0)) (vec (1.0, 0.0, 0.0)))

                  let across = get (Line.ofPointDirection (vec (0.0, 1.0, 0.0)) (vec (1.0, 1.0, 0.0)))

                  stated "Line.meet" "Two lines of one plane are met within it"

                  for s, expected in
                      [ 1e-150, "answered"
                        1e-163, "ZeroDivisor"
                        1e153, "answered"
                        1e155, "NonFiniteDivisor" ] do
                      Expect.equal
                          (outcome (
                              Line.meet
                                  0.0
                                  (Line.ofMultivector (scaled s (Line.toMultivector axis)))
                                  (Line.ofMultivector (scaled s (Line.toMultivector across)))
                          ))
                          expected
                          (sprintf "Line.meet at a scale of %g" s)

              testCase "a fold carries an infinity, a zero and a NaN, and refuses none"
              <| fun _ ->
                  let e1 = Multivector.basis 2
                  let e2 = Multivector.basis 3

                  let square s =
                      Multivector.geometricProduct (scaled s e1) (scaled s e1)
                      |> Multivector.coefficient 0

                  Expect.isTrue (Double.IsFinite(square 1e154)) "finite below the overflow"
                  Expect.equal (square 1e200) Double.PositiveInfinity "an infinity, carried"
                  Expect.equal (square 1e-200) 0.0 "a zero, carried"

                  let a = Multivector.add (scaled 1e200 e1) (scaled 1e200 e2)
                  let b = Multivector.subtract (scaled 1e200 e1) (scaled 1e200 e2)

                  Expect.isTrue
                      (Double.IsNaN(Multivector.geometricProduct a b |> Multivector.coefficient 0))
                      "two infinities that cancel are a NaN, carried"

              // ── far from the origin (compute#10 review, D1000010.1 §3) ──────────────────────────────

              testCase
                  "a round built from its centre loses its radius far from the origin, on every card that states it"
              <| fun _ ->
                  let statement = "Far from the origin a round loses its radius."

                  let pinned =
                      (farRounds |> List.map fst)
                      @ [ "PointPair.points"
                          "PointPair.kind"
                          "Circle.kind"
                          "Sphere.kind"
                          "Circle.side"
                          "Sphere.side" ]

                  for op in pinned do
                      stated op statement

                  for op, f in farRounds do
                      for d in [ 1e3; 1e6; 1e7 ] do
                          Expect.isLessThanOrEqual
                              (worstAt d f)
                              (1e-15 * d * d)
                              (sprintf "%s: off by up to about 1e-15 × D² at D = %g" op d)

                      Expect.isGreaterThan (worstAt 1e7 f) 1e-3 (sprintf "%s: the loss is real at D = 1e7" op)
                      Expect.isLessThan (worstAt 1.0 f) 1e-14 (sprintf "%s: near the origin it is not there" op)

                  // A radius below about 1e-8 × D is lost: zero or negative, tangent or imaginary, the wrong side.
                  let u3 = 1.0 / sqrt 3.0

                  let onDiagonal d r =
                      get (Sphere.ofCentreRadius (vec (d * u3, d * u3, d * u3)) r)

                  let tiny = onDiagonal 6.4e6 0.01
                  Expect.equal (bitsOf (get (Sphere.squaredRadius tiny))) (bitsOf -0.0) "r = 0.01 at 6.4e6: -0"
                  Expect.equal (Sphere.kind 0.0 tiny) (Ok(SphereKind.Round Reality.Tangent)) "and tangent"

                  let throughTiny r =
                      let s = onDiagonal 6.4e6 r
                      let c = get (Sphere.centre s)

                      let l =
                          get (Line.ofPointDirection (vec (c.X, c.Y, c.Z - 5.0 * r)) (vec (0.0, 0.0, 1.0)))

                      PointPair.points 0.0 (Line.meetSphere l s)

                  Expect.isTrue
                      (match throughTiny 0.01 with
                       | Ok(PairPoints.Tangent _) -> true
                       | _ -> false)
                      "a line through it meets it in one point"

                  Expect.equal (get (Sphere.squaredRadius (onDiagonal 6.4e6 0.1))) 0.0078125 "r = 0.1: 0.0078 for 0.01"

                  match throughTiny 0.1 with
                  | Ok(PairPoints.Real(a, b)) ->
                      let gap = abs ((get (Point.coordinates a)).Z - (get (Point.coordinates b)).Z)
                      Expect.isLessThan gap 0.18 "its two points are 0.177 apart, not 0.2"
                  | other -> failtestf "r = 0.1 at 6.4e6: two points expected, %A" other

                  let imaginary = onDiagonal 1e7 0.03
                  Expect.isLessThan (get (Sphere.squaredRadius imaginary)) 0.0 "r = 0.03 at 1e7: negative"
                  Expect.equal (Sphere.kind 0.0 imaginary) (Ok(SphereKind.Round Reality.Imaginary)) "and imaginary"

                  // Each read and test of a round, right for a unit round at 1e6, wrong for r = 0.03 at 1e7.
                  let count d r (wrong: Far -> bool) =
                      [ 0 .. farDraws - 1 ] |> List.filter (fun k -> wrong (farAt d k)) |> List.length

                  let sphereOf r (f: Far) = get (Sphere.ofCentreRadius f.C r)

                  let circleOf r (f: Far) =
                      get (Circle.ofCentreRadiusNormal f.C r f.N)

                  let pairOf r (f: Far) =
                      Line.meetSphere (get (Line.ofPointDirection f.C f.N)) (sphereOf r f)

                  let checks: (string * (float -> Far -> bool)) list =
                      [ "Sphere.kind", (fun r f -> Sphere.kind 0.0 (sphereOf r f) <> Ok(SphereKind.Round Reality.Real))
                        "Circle.kind", (fun r f -> Circle.kind 0.0 (circleOf r f) <> Ok(CircleKind.Round Reality.Real))
                        "PointPair.kind",
                        (fun r f -> PointPair.kind 0.0 (pairOf r f) <> Ok(PointPairKind.Round Reality.Real))
                        "PointPair.points",
                        (fun r f ->
                            match PointPair.points 0.0 (pairOf r f) with
                            | Ok(PairPoints.Real(a, b)) ->
                                let a, b = get (Point.coordinates a), get (Point.coordinates b)

                                let off (p: Fuaran.Compute.VectorAlgebra.Vec3) q =
                                    let e = minus p q
                                    sqrt (dot e e)

                                let top, bottom = along f.C f.N r, along f.C f.N -r

                                min (max (off a top) (off b bottom)) (max (off a bottom) (off b top)) > 0.01 * r
                            | _ -> true)
                        "Sphere.side",
                        (fun r f ->
                            Sphere.side 0.0 (upAt (along f.C f.E1 (0.9 * r))) (sphereOf r f)
                            <> Ok Side.Inside
                            || Sphere.side 0.0 (upAt (along f.C f.E1 (1.1 * r))) (sphereOf r f)
                               <> Ok Side.Outside)
                        "Circle.side",
                        (fun r f ->
                            Circle.side 0.0 (upAt (along f.C f.E1 (0.9 * r))) (circleOf r f)
                            <> Ok Side.Inside
                            || Circle.side 0.0 (upAt (along f.C f.E1 (1.1 * r))) (circleOf r f)
                               <> Ok Side.Outside) ]

                  for op, wrong in checks do
                      Expect.equal (count 1e6 1.0 (wrong 1.0)) 0 (sprintf "%s: right for a unit round at 1e6" op)

                      Expect.isGreaterThan
                          (count 1e7 0.03 (wrong 0.03))
                          (farDraws / 2)
                          (sprintf "%s: wrong for most rounds of radius 0.03 at 1e7" op)

                  // The centre is not lost.
                  for op, centre in
                      [ "Sphere.ofCentreRadius", (fun f -> get (Sphere.centre (unitSphere f)))
                        "Circle.ofCentreRadiusNormal", (fun f -> get (Circle.centre (unitCircle f))) ] do
                      stated op "The centre is read back to ordinary rounding"

                      Expect.isLessThanOrEqual
                          (worstAt 1e7 (fun f ->
                              let e = minus (centre f) f.C
                              sqrt (dot e e)))
                          (1e-15 * 1e7)
                          (sprintf "%s: the centre to ordinary rounding at 1e7" op)

                  Expect.equal
                      (cards ()
                       |> List.filter (fun c -> c.Interpretation.Rules |> List.exists (fun r -> r.Contains statement))
                       |> List.map _.Identity.Id
                       |> Set.ofList)
                      (pinned |> List.map idOf |> Set.ofList)
                      "every card that states it is pinned here"

              testCase
                  "a versor applied far from the origin leaves the image's radius lost, on every applyTo of a round"
              <| fun _ ->
                  let statement =
                      "A versor applied to a round far from the origin, or moving one far from it"

                  for op, f in farApplications do
                      stated op statement
                      let scale = if op.StartsWith "Dilator." then 4.0 else 1.0

                      for d in [ 1e3; 1e6; 1e7 ] do
                          Expect.isLessThanOrEqual
                              (worstAt d f)
                              (scale * 1e-15 * d * d)
                              (sprintf "%s: off by up to about %g × 1e-15 × D² at D = %g" op scale d)

                      Expect.isGreaterThan (worstAt 1e7 f) 1e-3 (sprintf "%s: the loss is real at D = 1e7" op)

                  // Moving a finished round back does not recover it, and moving one out loses it.
                  let back (f: Far) =
                      let t = get (Translator.ofVector (vec (-f.C.X, -f.C.Y, -f.C.Z)))
                      offBy 1.0 (Sphere.squaredRadius (Translator.applyToSphere t (unitSphere f)))

                  let out (f: Far) =
                      let t = get (Translator.ofVector f.C)
                      let s = get (Sphere.ofCentreRadius (vec (0.0, 0.0, 0.0)) 1.0)
                      offBy 1.0 (Sphere.squaredRadius (Translator.applyToSphere t s))

                  Expect.isGreaterThan (worstAt 1e7 back) 1e-3 "moved back from 1e7, still off"
                  Expect.isGreaterThan (worstAt 1e7 out) 1e-3 "moved out to 1e7, off"
                  Expect.isLessThanOrEqual (worstAt 1e7 out) (1e-15 * 1e14) "within the stated bound"

                  Expect.equal
                      (cards ()
                       |> List.filter (fun c -> c.Interpretation.Rules |> List.exists (fun r -> r.Contains statement))
                       |> List.map _.Identity.Id
                       |> Set.ofList)
                      (farApplications |> List.map (fst >> idOf) |> Set.ofList)
                      "every card that states it is pinned here"

              testCase
                  "a dilation far from the origin: the factor's bound on the pair, the circle and the sphere, both ways"
              <| fun _ ->
                  for op in [ "Dilator.applyToPointPair"; "Dilator.applyToCircle"; "Dilator.applyToSphere" ] do
                      stated op "off by up to about 2e-15 × max(1, s²) × E² for s up to 5"
                      stated op "up to about 3e-16 × s³ × E² for s above 5"
                      stated op "The radius to compare with E is the image's"

                  /// The squared radius of the unit round's image under a dilation by `s` about `about f`.
                  let shapes: (string * (Fuaran.Compute.VectorAlgebra.Vec3 -> float -> Far -> float)) list =
                      let by (about: Fuaran.Compute.VectorAlgebra.Vec3) s = get (Dilator.ofCentreFactor about s)

                      [ "pair",
                        (fun about s f ->
                            get (PointPair.squaredRadius (Dilator.applyToPointPair (by about s) (unitPair f))))
                        "circle",
                        (fun about s f ->
                            get (Circle.squaredRadius (Dilator.applyToCircle (by about s) (unitCircle f))))
                        "sphere",
                        (fun about s f ->
                            get (Sphere.squaredRadius (Dilator.applyToSphere (by about s) (unitSphere f)))) ]

                  let origin = vec (0.0, 0.0, 0.0)

                  for shape, image in shapes do
                      let aboutCentre s (f: Far) = abs (image f.C s f - s * s)
                      let aboutOrigin s (f: Far) = abs (image origin s f - s * s)

                      // About its own centre E is D: within 1e-15 × max(1, s²) × D², for a factor below one too.
                      for s in [ 0.01; 0.1; 2.0 ] do
                          for d in [ 1e3; 1e7 ] do
                              Expect.isLessThanOrEqual
                                  (worstAt d (aboutCentre s))
                                  (1e-15 * max 1.0 (s * s) * d * d)
                                  (sprintf "%s: s = %g about its centre at D = %g" shape s d)

                      // The image's radius is what E is compared with: shrunk where it stands, a round is lost.
                      Expect.isLessThanOrEqual
                          (worstAt 1e3 (aboutCentre 0.01) / 1e-4)
                          1e-4
                          (sprintf "%s: shrunk by 0.01 at D = 1e3, still accurate" shape)

                      Expect.isGreaterThan
                          (worstAt 1e7 (aboutCentre 0.01) / 1e-4)
                          1.0
                          (sprintf "%s: shrunk by 0.01 at D = 1e7, off by more than itself" shape)

                      Expect.isGreaterThan
                          (worstAt 1e7 (aboutCentre 0.1))
                          1e-3
                          (sprintf "%s: shrunk by 0.1 at D = 1e7, the loss is real" shape)

                      // About the origin E is D, and a large factor adds more: up to about 3e-16 × s³ × E².
                      Expect.isLessThanOrEqual
                          (worstAt 1e3 (aboutOrigin 2.0))
                          (1e-15 * 4.0 * 1e6)
                          (sprintf "%s: s = 2 about the origin, within 1e-15 × s² × D²" shape)

                      Expect.isLessThanOrEqual
                          (worstAt 1e3 (aboutOrigin 100.0))
                          (3e-16 * 1e6 * 1e6)
                          (sprintf "%s: s = 100 about the origin, within 3e-16 × s³ × E²" shape)

                      Expect.isGreaterThan
                          (worstAt 1e3 (aboutOrigin 100.0))
                          (1e-15 * 1e4 * 1e6)
                          (sprintf "%s: s = 100 about the origin, beyond 1e-15 × s² × D²" shape)

                      // About a point well away from both the round and the origin, three times its distance from
                      // the origin, E is its distance from that point: the bounds hold against E, and the loss is
                      // real.
                      let away s (f: Far) =
                          let d = sqrt (dot f.C f.C)
                          let q = vec (3.0 * d * f.E2.X, 3.0 * d * f.E2.Y, 3.0 * d * f.E2.Z)
                          let e = max d (sqrt (dot (minus f.C q) (minus f.C q)))
                          abs (image q s f - s * s), e

                      for s, bound in [ 0.1, 2e-15; 10.0, 3e-16 * 1e3 ] do
                          for d in [ 1e3; 1e6 ] do
                              Expect.isLessThanOrEqual
                                  (worstAt d (fun f ->
                                      let err, e = away s f
                                      err / (bound * e * e)))
                                  1.0
                                  (sprintf "%s: s = %g about a point 3D away at D = %g, within the bound in E" shape s d)

                          Expect.isGreaterThan
                              (worstAt 1e6 (away s >> fst))
                              1e-4
                              (sprintf "%s: s = %g about a point 3D away at D = 1e6, the loss is real" shape s)

              testCase "a round formed as a product loses its radius faster, on every card that states it"
              <| fun _ ->
                  let through = "Far from the origin this round loses its radius faster"
                  let joined = "Joined or met far from the origin, rounds lose their radius"

                  for op, f in farProducts do
                      stated op (if op.StartsWith "Blade." then joined else through)
                      Expect.isLessThanOrEqual (worstAt 1e3 f) 1e-6 (sprintf "%s: about 1e-7 at D = 1e3" op)
                      Expect.isLessThanOrEqual (worstAt 1e4 f) 1e-3 (sprintf "%s: about 1e-4 at D = 1e4" op)
                      Expect.isGreaterThan (worstAt 1e5 f) 0.03 (sprintf "%s: lost at D = 1e5" op)

                      Expect.isLessThanOrEqual
                          (worstAt 1e4 f)
                          (1e-15 * 1e12)
                          (sprintf "%s: about 1e-16 × D³ at D = 1e4" op)

                  // The pair's centre stays near: off by up to about 1e-16 × D².
                  Expect.isLessThanOrEqual
                      (worstAt 1e7 (fun f ->
                          let c =
                              get (
                                  PointPair.centre (
                                      PointPair.through (upAt (along f.C f.E1 1.0)) (upAt (along f.C f.E1 -1.0))
                                  )
                              )

                          let e = minus c f.C
                          sqrt (dot e e)))
                      (2e-16 * 1e14)
                      "PointPair.through: its centre is off by up to about 1e-16 × D²"

                  stated "PointPair.through" "its centre is off by up to about 1e-16 × D²"

                  Expect.equal
                      (cards ()
                       |> List.filter (fun c ->
                           c.Interpretation.Rules
                           |> List.exists (fun r -> r.Contains through || r.Contains joined))
                       |> List.map _.Identity.Id
                       |> Set.ofList)
                      (farProducts |> List.map (fst >> idOf) |> Set.ofList)
                      "every card that states it is pinned here"

              testCase "a flat through points loses its position far from the origin; one from its parameters does not"
              <| fun _ ->
                  stated "Plane.through" "Far from the origin the plane through three points loses its position"
                  stated "Line.through" "Far from the origin the line through two points loses its position"

                  for op, f in [ "Plane.through", planeThroughOff; "Line.through", lineThroughOff ] do
                      for d in [ 1e3; 1e6; 1e7 ] do
                          Expect.isLessThanOrEqual
                              (worstAt d f)
                              (2e-16 * d * d)
                              (sprintf "%s: off by up to about 1e-16 × D² at D = %g" op d)

                      Expect.isGreaterThan (worstAt 1e7 f) 1e-3 (sprintf "%s: about 0.01 at D = 1e7" op)

                  let byNormal (f: Far) =
                      let p = get (Plane.ofNormalDistance f.N (dot f.N f.C))
                      abs (get (Plane.signedDistance (upAt (along f.C f.E1 1.0)) p))

                  let byDirection (f: Far) =
                      offLine (get (Line.ofPointDirection f.C f.E1)) f

                  Expect.isLessThan (worstAt 1e7 byNormal) 1e-6 "Plane.ofNormalDistance does not lose it"
                  Expect.isLessThan (worstAt 1e7 byDirection) 1e-6 "Line.ofPointDirection does not lose it"

              testCase
                  "a history inherits the loss far from the origin, and every card that states it says where it does not apply"
              <| fun _ ->
                  let naming = GeometricAlgebraOpsVectors.naming

                  let added (form: Fuaran.Compute.GeometricAlgebraOps.Form) =
                      match
                          Fuaran.Compute.GeometricAlgebraOps.GeometricOps.apply
                              (Fuaran.Compute.GeometricAlgebraOps.GeometricOp.Add("x", form))
                              (Fuaran.Compute.GeometricAlgebraOps.GeometricState.empty naming)
                      with
                      | Ok s -> Fuaran.Compute.GeometricAlgebraOps.GeometricState.tryFind "x" s
                      | Error e -> failtestf "the Add was refused: %A" e

                  let sphereAdded (f: Far) =
                      match added (Fuaran.Compute.GeometricAlgebraOps.Form.Sphere(f.C, 1.0)) with
                      | Some(Fuaran.Compute.GeometricAlgebraOps.GeometricObject.Sphere s) ->
                          offBy 1.0 (Sphere.squaredRadius s)
                      | other -> failtestf "a sphere expected, %A" other

                  let pairAdded (f: Far) =
                      match
                          added (
                              Fuaran.Compute.GeometricAlgebraOps.Form.PointPair(along f.C f.E1 1.0, along f.C f.E1 -1.0)
                          )
                      with
                      | Some(Fuaran.Compute.GeometricAlgebraOps.GeometricObject.PointPair p) ->
                          offBy 1.0 (PointPair.squaredRadius p)
                      | other -> failtestf "a point pair expected, %A" other

                  for op in [ "GeometricOps.apply"; "GeometricOps.applyAll" ] do
                      stated op "Far from the origin a round loses its radius, as the algebra's cards state"

                  Expect.isLessThanOrEqual (worstAt 1e7 sphereAdded) (1e-15 * 1e14) "an added sphere: 1e-15 × D²"
                  Expect.isGreaterThan (worstAt 1e7 sphereAdded) 1e-3 "and lost at 1e7"
                  Expect.isLessThanOrEqual (worstAt 1e3 pairAdded) 1e-6 "an added pair: about 1e-7 at 1e3"
                  Expect.isGreaterThan (worstAt 1e5 pairAdded) 0.03 "and lost at 1e5"

                  // Every card that states a loss far from the origin says, in doesNotApply, where it does not.
                  let farCards =
                      cards ()
                      |> List.filter (fun c ->
                          c.Interpretation.Rules
                          |> List.exists (fun r ->
                              r.Contains "far from the origin" || r.Contains "Far from the origin"))

                  Expect.equal (List.length farCards) 41 "the cards that state it"

                  for c in farCards do
                      Expect.isTrue
                          (c.Applicability.DoesNotApply
                           |> List.exists (fun s -> s.Contains "unless a nearby origin is first subtracted"))
                          (sprintf "%s says where it does not apply" c.Identity.Id)

                  Expect.equal
                      (cards ()
                       |> List.filter (fun c -> not (List.isEmpty c.Applicability.DoesNotApply))
                       |> List.length)
                      41
                      "and no other card carries doesNotApply"

              testCase "Dilator.ofFactor's coefficients are rounded more than once"
              <| fun _ ->
                  stated "Dilator.ofFactor" "s + 1 and s − 1 are each rounded"

                  let index0 =
                      get (Dilator.ofFactor 1.3266674755718648)
                      |> Dilator.toMultivector
                      |> Multivector.coefficient 0

                  Expect.equal (bitsOf index0) (bitsOf 1.0100044381337678) "the coefficient the card names"
                  Expect.notEqual (bitsOf index0) (bitsOf 1.0100044381337676) "not the correctly rounded value"

              testCase "the law vectors that pin a stated limit hold the outcome the card states"
              <| fun _ ->
                  let outcomes = lawOutcomes ()

                  for id, expected in lawPins do
                      match Map.tryFind id outcomes with
                      | Some actual -> Expect.equal actual expected (sprintf "%s holds %s" id expected)
                      | None -> failtestf "the law vector %s that pins a stated limit is missing" id

                  stated "Motor.ofMatrix" "by 2^-537 it is refused ZeroDivisor"
                  stated "Line.nearestPoint" "A coordinate that overflows is an infinity" ]
