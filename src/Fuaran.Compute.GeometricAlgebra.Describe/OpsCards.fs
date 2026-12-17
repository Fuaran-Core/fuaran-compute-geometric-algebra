namespace Fuaran.Compute.GeometricAlgebra.Describe

open Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.GeometricAlgebraOps` (compute#10, `D1000010.1`), one per row of
/// `GeometricAlgebraOpsOperations.exactness`. Every operation is pinned. A state, an op, a list of ops
/// and a naming are values of the host program, which a call cannot carry, so the host supplies each.
module internal OpsCards =

    open Author

    let private pinned =
        "a result as differing between hosts: replay builds every object and versor through the algebra's published constructors, the same bits on every host"

    let private conventions =
        [ "a state is a set of named objects, in ascending order of name under the caller's naming"
          "an op carries parameters, never a coefficient: points, directions and vectors as a Vec3 of Fuaran.Compute.VectorAlgebra"
          "a refused op leaves the state the caller holds as it was" ]

    let private op operation summary answers arguments refusals outputs rules say neverSay : Authored =
        let c = card operation summary answers

        { c with
            Meaning = { c.Meaning with Assumes = conventions }
            Arguments = arguments
            Refusals = refusals
            Outputs = outputs
            Interpretation = reading rules say (pinned :: neverSay)
            Presentation = shown [ "the answer" ] }

    /// compute#10 review (D1000010.1 §3): the algebra's loss far from the origin reaches a history.
    let private farRounds =
        "Far from the origin a round loses its radius, as the algebra's cards state, and nothing is refused for it: an Add of a sphere or a circle builds it from its centre, its squared radius off by up to about 1e-15 × D² at a distance D from the origin; an Add of a point pair builds it through its two points, off by about 1e-16 × D³ or more for points about 1 apart; and a moved round is off as the applyTo functions state. Subtract a nearby origin from the coordinates of every op before building the history; moving a finished round back does not recover its radius."

    let private farNotRound =
        "a history whose rounds lie far from the origin compared with their size, unless a nearby origin is first subtracted from the coordinates of its ops: their squared radii are off by up to about 1e-15 × D² from a centre and about 1e-16 × D³ or more through points"

    let private withFar (a: Authored) : Authored =
        if a.Operation = "GeometricOps.apply" || a.Operation = "GeometricOps.applyAll" then
            { a with
                Applicability =
                    { a.Applicability with
                        DoesNotApply = a.Applicability.DoesNotApply @ [ farNotRound ] } }
        else
            a

    let private unknownName =
        refusal "UnknownName" "an object has the op's name" "add the object first, or name one the state holds"

    let private nameAlreadyPresent =
        refusal
            "NameAlreadyPresent"
            "no object has the name an Add gives"
            "remove that object first, or choose another name"

    let private geometry =
        refusal
            "Geometry"
            "the algebra's constructor accepts every parameter"
            "repair the parameter the carried refusal names: a non-finite value, a zero direction, a factor that is not positive or a negative radius"

    let private notANumber =
        refusal
            "NotANumber"
            "the object the op leaves holds no NaN"
            "the algebra's product overflowed into a NaN; the state never holds one, so rescale the object or the op"

    let private notInvertible =
        refusal
            "NotInvertible"
            "the op has an inverse"
            "a Remove has none: undo it by truncating the history and replaying"

    let private inverseRefused =
        refusal
            "InverseRefused"
            "the state after the op accepts its inverse"
            "the inverse would be refused (a scale whose reciprocal overflows, or a result that undone would hold a NaN); the refusal it carries says why"

    let private applyRefusals =
        [ unknownName; nameAlreadyPresent; geometry; notANumber ]

    let private naming =
        host "naming" "the naming: how the caller's names compare and how they are spelled on the wire"

    let private stateArgument = host "s" "the state"
    let private opArgument = host "op" "the op"

    let private stateResult =
        result "The state." [ "state", "The named objects, in ascending order of name." ]

    let authored: Authored list =
        [ op
              "GeometricState.empty"
              "The state that holds nothing, its names compared and spelled by a naming."
              "What is the empty state under this naming?"
              [ naming ]
              []
              stateResult
              [ "Nothing is computed." ]
              []
              []
          op
              "GeometricState.toList"
              "Every name and its object, in ascending order of name under the state's naming."
              "Which objects does this state hold?"
              [ stateArgument ]
              []
              (result "The entries." [ "entries", "Each name with its object, in ascending order of name." ])
              [ "The objects are those the ops built, as they built them." ]
              []
              []
          op
              "GeometricState.tryFind"
              "The object of a name, if one has it."
              "Which object has this name?"
              [ host "name" "the name"; stateArgument ]
              []
              (result "The object." [ "object", "The object, or none where no object has the name." ])
              [ "A name is found by the naming's comparison." ]
              []
              []
          op
              "GeometricState.count"
              "How many objects a state holds."
              "How many objects does this state hold?"
              [ stateArgument ]
              []
              (result "The count." [ "count", "The number of objects." ])
              [ "The count is exact." ]
              [ "The state holds {result} objects." ]
              []
          op
              "GeometricOps.apply"
              "The state after an op, or its refusal by name; total, and never a throw. The name is read first, then the parameters, through the algebra's constructor in the order the op lists them; nothing is normalised."
              "What is the state after this op?"
              [ opArgument; stateArgument ]
              applyRefusals
              stateResult
              [ "Every object and versor is the algebra's, so a result is the algebra's bits. An infinity is a value and stays; a NaN is refused."
                farRounds ]
              []
              [ "the objects as normalised" ]
          op
              "GeometricOps.canApply"
              "Whether apply would answer, with its refusal otherwise: apply with its state discarded."
              "Would this op apply to this state?"
              [ opArgument; stateArgument ]
              applyRefusals
              (result "Nothing, or the refusal." [ "answer", "Nothing where apply would answer." ])
              [ "It answers exactly when apply answers." ]
              []
              []
          op
              "GeometricOps.applyAll"
              "Each op in turn, in the order given: the state at the end, and each refused op's index and refusal. A refused op leaves the state as it was, and the next op is applied after it."
              "What is the state after these ops, and which were refused?"
              [ host "ops" "the ops, in order"; stateArgument ]
              []
              (result
                  "The state and the refusals."
                  [ "state", "The state after the ops that applied."
                    "refused", "Each refused op's index and its refusal." ])
              [ "The ops are applied as apply applies each; nothing is refused for the list as a whole."
                farRounds ]
              []
              [ "the run as all applied: read the refusals" ]
          op
              "GeometricOps.invert"
              "The op that undoes an op applied to the state before it. Add's is the Remove of its name; Rotate's and Screw's negate the angle (and the distance); Translate's negates the vector; Scale's is by 1.0 / factor about the same centre; Reflect is its own; Remove has none."
              "Which op undoes this op on this state?"
              [ opArgument; stateArgument ]
              (applyRefusals @ [ notInvertible; inverseRefused ])
              (result "The inverse op." [ "op", "The op that undoes the op." ])
              [ "An op the state refuses has no inverse, and its refusal is the answer; an inverse the state after the op would refuse is refused InverseRefused."
                "No transform's inverse is exact in general: in binary64 the state comes back to rounding, and there is no bound on the error. The law family pins the largest error over one stated sample at seed 731, and other samples exceed it." ]
              []
              [ "the inverse as restoring the state bit for bit"
                "any bound on the round-trip error" ]
          op
              "GeometricOps.encode"
              "The canonical text of an op: its members sorted, the name as the naming spells it, and every float its IEEE-754 bit pattern in sixteen lowercase hex digits, a Vec3's three concatenated."
              "What is the canonical text of this op?"
              [ naming; opArgument ]
              []
              (result "The text." [ "text", "The op's canonical JSON text." ])
              [ "The text is exact: decode reads the op back bit for bit, -0.0 included." ]
              []
              []
          op
              "GeometricOps.decode"
              "The op a text spells, or why it spells none: not json, an unknown op, the members, a member that is not its count of lowercase hex digits, or the naming's reason for a name."
              "Which op does this text spell?"
              [ naming; host "text" "the op's canonical text" ]
              [ refusal
                    "String"
                    "the text spells an op"
                    "the reason names the fault: repair the text, or the name the naming refused" ]
              (result "The op." [ "op", "The op the text spells." ])
              [ "decode of encode is the op bit for bit; a NaN reads back as a NaN." ]
              []
              []
          op
              "GeometricOps.streamWitness"
              "The op-stream witness of apply, encode and decode, with which an append-only, hash-chained history of ops is appended to, verified and replayed."
              "Which witness chains, verifies and replays a history of these ops?"
              [ naming ]
              []
              (result "The witness." [ "witness", "apply, encode and decode, under the naming." ])
              [ "Replay builds every object through the algebra's constructors and computes nothing of its own." ]
              []
              []
          op
              "GeometricOps.compact"
              "A list of ops with each run of adjacent rigid ops of one object answered as one op: translations merged by the sum of their vectors, rotations and screws about one axis (the same point and direction bit for bit) by the sum of their angles and distances."
              "What shorter list of ops reaches the same state?"
              [ host "ops" "the ops, in order"; stateArgument ]
              []
              (result "The ops." [ "ops", "The compacted ops." ])
              [ "A scale, a reflection, an Add, a Remove, an op on another object, a refused op and a rigid op that does not merge each end a run."
                "Applying the answer reaches the state the ops reach to rounding, and there is no bound on the error. The law family pins the largest error over one stated sample at seed 731, and other samples exceed it." ]
              []
              [ "the compacted ops as reaching the same state bit for bit"
                "any bound on the error" ] ]
        |> List.map withFar
