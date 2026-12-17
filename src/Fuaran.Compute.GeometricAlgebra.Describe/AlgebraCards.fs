namespace Fuaran.Compute.GeometricAlgebra.Describe

open Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.GeometricAlgebra` (compute#10, `D1000010.1`), one per row of
/// `GeometricAlgebraOperations.exactness`. Every operation is pinned: `+ − × ÷` and `√` in one stated
/// order, and the pinned sine, cosine and arc tangent of `Fuaran.Compute.Elementary`, so a result is the same
/// bits on every host. A multivector, an object and a versor are values of the host program, which a call
/// cannot carry, so the host supplies each; a scale, an index, an angle, a distance, a radius, a factor, a
/// threshold and a bivector's three coefficients are call arguments. A point, a direction and a vector are a
/// `Vec3` and a similarity a `Mat4` of `Fuaran.Compute.VectorAlgebra`, supplied by the host. The answers are
/// multivectors, objects and versors, so the cards carry no worked example: the law vectors hold the answers.
module internal AlgebraCards =

    open Author

    let private pinned =
        "a result as differing between hosts: every operation is formed in one stated order, the same bits on every host"

    let private conventions =
        [ "the algebra is the conformal model of Euclidean space: thirty-two coefficients, index 0 the scalar, 1 to 5 the vectors n0, e1, e2, e3 and n-infinity, and 31 the pseudoscalar"
          "a point, a direction and a vector are a Vec3 of Fuaran.Compute.VectorAlgebra, read X, Y, Z"
          "a bivector is its three coefficients on e1^e2, e1^e3 and e2^e3, in that order, and is not a Vec3"
          "nothing is normalised unless the operation says so" ]

    /// What a fold of rounded products and sums answers at the edges of the doubles: nothing is refused for
    /// it, so the limit is stated (D1000010.1).
    let private folds =
        "Each coefficient is a fold of rounded products and sums: a product or a sum beyond the largest double is an infinity, one below the least subnormal is zero, and two infinities that cancel are a NaN; the answer carries each and nothing is refused for it."

    /// What a refused NaN and an answered infinity mean for an operation that checks its answer.
    let private checkedFolds =
        "Each coefficient is a fold of rounded products and sums: an answer that would hold a NaN is refused NotANumber, and one that holds an infinity is answered."

    // ---- the refusals, named for cases of GeometryRefusal and MatrixRefusal ---------------------------

    let private nonFiniteCoordinate =
        refusal
            "NonFiniteCoordinate"
            "every coordinate of a point argument is finite"
            "repair the coordinate that is a NaN or an infinity"

    let private zeroDirection =
        refusal
            "ZeroDirection"
            "the direction or normal is not zero"
            "a zero direction names no line, plane or axis; supply one with a non-zero component"

    let private nonFiniteDirection =
        refusal
            "NonFiniteDirection"
            "every component of the direction or normal is finite and its norm is within the range of the doubles"
            "repair the component that is a NaN or an infinity, or scale the direction down"

    let private negativeRadius =
        refusal "NegativeRadius" "the radius is not negative" "a radius is a length; supply its magnitude"

    let private nonFiniteRadius =
        refusal "NonFiniteRadius" "the radius is finite" "repair the radius that is a NaN or an infinity"

    let private nonFiniteDistance =
        refusal "NonFiniteDistance" "the distance is finite" "repair the distance that is a NaN or an infinity"

    let private zeroDivisor =
        refusal
            "ZeroDivisor"
            "the divisor the operation forms is not zero"
            "the operand has no weight, is degenerate for this reading (a blade at infinity), or is so small that the divisor it forms underflows to zero; check its kind first, or rescale it toward one"

    let private nonFiniteDivisor =
        refusal
            "NonFiniteDivisor"
            "the divisor the operation forms is finite"
            "a coefficient is a NaN or an infinity, or the operand is so large that the divisor it forms overflows; repair the coefficient or rescale the operand toward one"

    let private invalidThreshold =
        refusal
            "InvalidThreshold"
            "the threshold tau is zero or positive and finite"
            "supply a threshold that is not negative, not a NaN and not an infinity; 0 is the exact comparison"

    let private notANumber =
        refusal
            "NotANumber"
            "the answer holds no NaN"
            "an operand held a NaN, or its arithmetic overflowed into one; repair the operand or rescale it"

    let private nonFiniteAngle =
        refusal "NonFiniteAngle" "the angle is finite" "repair the angle that is a NaN or an infinity"

    let private nonFiniteTranslation =
        refusal
            "NonFiniteTranslation"
            "every component of the translation is finite"
            "repair the component that is a NaN or an infinity; for an interpolation, a parameter whose product with the logarithm overflows is refused this way"

    let private nonFiniteFactor =
        refusal "NonFiniteFactor" "the factor is finite" "repair the factor that is a NaN or an infinity"

    let private nonPositiveFactor =
        refusal
            "NonPositiveFactor"
            "the factor is positive"
            "a dilation's factor is above zero; a reflection is its own versor"

    let private nonFiniteBivector =
        refusal
            "NonFiniteBivector"
            "every coefficient of the bivector is finite and its norm is within the range of the doubles"
            "repair the coefficient that is a NaN or an infinity, or reduce the bivector; for an interpolation, a parameter whose product with the logarithm overflows is refused this way"

    let private nonFiniteParameter =
        refusal "NonFiniteParameter" "the interpolation parameter t is finite" "repair t, a NaN or an infinity"

    let private negativeSquaredNorm =
        refusal
            "NegativeSquaredNorm"
            "the versor times its reverse is positive"
            "the coefficients name no versor of this kind; rebuild it from its parameters"

    let private noRotationPlane =
        refusal
            "NoRotationPlane"
            "the rotation's bivector part is not zero, or its scalar part is positive"
            "a half-turn read from a rotor whose bivector part is zero determines no plane; supply the rotation's plane another way"

    let private divisors = [ zeroDivisor; nonFiniteDivisor; notANumber ]

    /// The range of a divisor formed as a product of the operand's coefficients with themselves (an
    /// object's or a versor's square, or a weight of an image under a sandwich), stated where it is formed
    /// (D1000010.1): the call is refused, or the answer formed from a subnormal, only at these sizes.
    let private quadraticLimit =
        "The divisor is quadratic in the operand's coefficients. For coefficients near 1e-160 (between about 1.6e-162 and 1.5e-154) it is subnormal, and the answer formed from it is answered and can lose accuracy, up to all of it; below about 1.6e-162 it is zero and the call is refused ZeroDivisor; above about 1.3e154 it overflows and the call is refused NonFiniteDivisor. An operand rescaled toward one is answered accurately."

    // ---- the card builder --------------------------------------------------------------------------

    let private op operation summary answers arguments refusals outputs rules say neverSay : Authored =
        let c = card operation summary answers

        { c with
            Meaning = { c.Meaning with Assumes = conventions }
            Arguments = arguments
            Refusals = refusals
            Outputs = outputs
            Interpretation = reading rules say (pinned :: neverSay)
            Presentation = shown [ "the answer" ] }

    let private mv (name: string) (meaning: string) = host name meaning

    let private tauArgument =
        bounded
            "tau"
            "The threshold a norm or a statistic is compared with, in the units the operation states; 0 is the exact comparison."
            (Some 0.0)
            None

    // ---- the multivector ---------------------------------------------------------------------------

    let private multivectorResult =
        result "The multivector." [ "coefficients", "The thirty-two coefficients, in index order." ]

    let private unary operation summary answers =
        op
            operation
            summary
            answers
            [ mv "a" "the multivector" ]
            []
            multivectorResult
            [ "Each coefficient is a copy or an exact negation: exact on every input." ]
            []
            []

    let private binary operation summary answers rule =
        op
            operation
            summary
            answers
            [ mv "a" "the first multivector"; mv "b" "the second multivector" ]
            []
            multivectorResult
            [ rule ]
            []
            [ "the result as exact: its products and sums are rounded doubles" ]

    let private multivectorCards: Authored list =
        [ op
              "Multivector.init"
              "The multivector whose coefficient at each index is what a host function answers for it, asked once for each index in ascending order."
              "Which multivector does this function of the index describe?"
              [ host "f" "a function from a blade index, 0 to 31, to its coefficient" ]
              []
              multivectorResult
              [ "Each coefficient is the function's answer, copied." ]
              []
              []
          op
              "Multivector.ofScalar"
              "The scalar s as a multivector: s at index 0 and +0.0 at every other index."
              "What is this number as a multivector?"
              [ call "s" "The scalar." ]
              []
              multivectorResult
              [ "The scalar is copied." ]
              [ "The multivector is the scalar {s}." ]
              []
          op
              "Multivector.basis"
              "The basis blade of an index: 1 at that index and +0.0 elsewhere. Index 0 is the scalar 1, 1 to 5 are n0, e1, e2, e3 and n-infinity, and 31 is the pseudoscalar."
              "Which basis blade has this index?"
              [ bounded
                    "index"
                    "The blade index, 0 to 31; outside that range the function raises."
                    (Some 0.0)
                    (Some 31.0) ]
              []
              multivectorResult
              [ "An index outside 0 to 31 is an argument error and raises, as an array read would; it is not a refusal." ]
              [ "The blade of index {index}." ]
              []
          op
              "Multivector.coefficient"
              "The coefficient of the blade of an index, read."
              "What is this multivector's coefficient on this blade?"
              [ bounded
                    "index"
                    "The blade index, 0 to 31; outside that range the function raises."
                    (Some 0.0)
                    (Some 31.0)
                mv "a" "the multivector" ]
              []
              (result "The coefficient." [ "value", "The coefficient, copied." ])
              [ "An index outside 0 to 31 raises; the coefficient is copied, exact." ]
              [ "The coefficient on blade {index} is {result}." ]
              []
          op
              "Multivector.toArray"
              "The thirty-two coefficients in index order, as a fresh array."
              "What are this multivector's coefficients?"
              [ mv "a" "the multivector" ]
              []
              (result "The coefficients." [ "coefficients", "The thirty-two coefficients, in index order." ])
              [ "The coefficients are copied, exact." ]
              []
              []
          op
              "Multivector.grade"
              "The grade projection: a copy of the coefficients of grade g and +0.0 elsewhere. A grade the algebra does not have (below zero or above five) projects to the zero multivector."
              "What is this multivector's part of this grade?"
              [ call "g" "The grade, 0 to 5; any other integer answers the zero multivector."
                mv "a" "the multivector" ]
              []
              multivectorResult
              [ "Each coefficient is copied, exact; a grade outside 0 to 5 answers zero and is not refused." ]
              [ "The grade-{g} part is {result}." ]
              []
          binary
              "Multivector.add"
              "The sum of two multivectors: one rounded sum for each coefficient."
              "What is the sum of these two multivectors?"
              "Each coefficient is one rounded sum: correctly rounded; a sum beyond the largest double is an infinity, and two infinities of opposite sign a NaN, carried and not refused."
          binary
              "Multivector.subtract"
              "The difference of two multivectors: one rounded difference for each coefficient."
              "What is this multivector minus that one?"
              "Each coefficient is one rounded difference: correctly rounded; a difference beyond the largest double is an infinity, and two infinities of one sign a NaN, carried and not refused."
          op
              "Multivector.scale"
              "A multivector scaled by a number: one rounded product for each coefficient, the scalar first."
              "What is this multivector scaled by this number?"
              [ call "s" "The scale."; mv "a" "the multivector" ]
              []
              multivectorResult
              [ "Each coefficient is one rounded product: correctly rounded; a product beyond the largest double is an infinity, and an infinity times a zero a NaN, carried and not refused." ]
              [ "The multivector scaled by {s} is {result}." ]
              [ "the result as exact: its products are rounded doubles" ]
          unary
              "Multivector.negate"
              "The negative of a multivector: every coefficient negated exactly, a zero's sign included."
              "What is the negative of this multivector?"
          unary
              "Multivector.reverse"
              "The reverse: the blades of grade 2 and 3 negated exactly."
              "What is the reverse of this multivector?"
          unary
              "Multivector.gradeInvolution"
              "The grade involution: the blades of odd grade negated exactly."
              "What is the grade involution of this multivector?"
          unary
              "Multivector.dual"
              "The dual A ⌋ I⁻¹, as a signed permutation of the coefficients: copies and exact negation, no arithmetic."
              "What is the dual of this multivector?"
          unary
              "Multivector.undual"
              "The undual A ⌋ I, the inverse permutation of the dual: the undual of a dual is the multivector bit for bit when it holds no NaN."
              "What is the undual of this multivector?"
          binary
              "Multivector.geometricProduct"
              "The geometric product A B: every output from +0.0, the 1,024 terms in ascending order of the left index, the right index and the output; no coefficient it returns is -0.0."
              "What is the geometric product of these two multivectors?"
              folds
          binary
              "Multivector.outerProduct"
              "The outer product A ∧ B: the terms of the geometric product that raise the grade, in the order they have there."
              "What is the outer product of these two multivectors?"
              folds
          binary
              "Multivector.leftContraction"
              "The left contraction A ⌋ B, the one inner product the package publishes: the terms of the geometric product that lower the right operand's grade by the left's, in their order there."
              "What is the left contraction of this multivector onto that one?"
              folds
          op
              "Multivector.scalarProduct"
              "The scalar product A ∗ B: the scalar coefficient of the geometric product, bit for bit."
              "What is the scalar product of these two multivectors?"
              [ mv "a" "the first multivector"; mv "b" "the second multivector" ]
              []
              (result "The scalar product." [ "value", "The scalar coefficient of the geometric product." ])
              [ folds ]
              [ "The scalar product is {result}." ]
              [ "the result as exact: its products and sums are rounded doubles" ]
          op
              "Multivector.squaredNorm"
              "The squared norm A ∗ Ã: a signed number and not a length, negative on a blade of negative signature."
              "What is the squared norm of this multivector?"
              [ mv "a" "the multivector" ]
              []
              (result "The squared norm." [ "value", "A times its reverse, a signed number." ])
              [ folds; "The value can be negative: it is not the square of a length." ]
              [ "The squared norm is {result}." ]
              [ "the squared norm as a length or as never negative" ] ]

    // ---- the blades ---------------------------------------------------------------------------------

    let private bladeCards: Authored list =
        [ binary
              "Blade.join"
              "The join A ∧ B of two blades: one outer product."
              "What is the join of these two blades?"
              folds
          binary
              "Blade.meet"
              "The meet B* ⌋ A: the dual of the second blade, by the permutation, contracted onto the first. With the operands exchanged it is the same blade up to a sign."
              "What is the meet of these two blades?"
              folds
          op
              "Blade.inverse"
              "A blade's inverse X̃ / (X ∗ X̃), each coefficient divided once. It is not the inverse of a general multivector."
              "What is the inverse of this blade?"
              [ mv "x" "the blade" ]
              divisors
              multivectorResult
              [ checkedFolds
                "The divisor X ∗ X̃ is refused where it is zero (a null blade) or not finite."
                quadraticLimit ]
              []
              [ "the inverse of a multivector that is not a blade" ]
          op
              "Blade.meetWithin"
              "The meet within a span j, a blade that contains both operands: (B ⌋ J⁻¹) ⌋ A. With the pseudoscalar for j it is the meet."
              "What is the meet of these two blades within this span?"
              [ mv "j" "the span, a blade containing both operands"
                mv "a" "the first blade"
                mv "b" "the second blade" ]
              divisors
              multivectorResult
              [ checkedFolds; "Refused as the inverse of the span is."; quadraticLimit ]
              []
              [] ]

    // ---- the objects ---------------------------------------------------------------------------------

    /// The coefficients an object type carries, by name and index.
    let private carried =
        [ "Point", "the point's coefficients on n0, e1, e2, e3 and n-infinity (indices 1 to 5)"
          "PointPair", "the point pair's ten bivector coefficients (indices 6 to 15)"
          "Line", "the line's six coefficients (indices 18, 20, 21, 23, 24 and 25)"
          "Circle", "the circle's ten trivector coefficients (indices 16 to 25)"
          "Plane", "the plane's four coefficients (indices 27 to 30)"
          "Sphere", "the sphere's five coefficients (indices 26 to 30)" ]
        |> Map.ofList

    let private article =
        [ "Point", "a point"
          "PointPair", "a point pair"
          "Line", "a line"
          "Circle", "a circle"
          "Plane", "a plane"
          "Sphere", "a sphere" ]
        |> Map.ofList

    let private objectResult (kind: string) =
        result "The object." [ "coefficients", carried[kind] ]

    let private pointResult =
        result "The Euclidean point." [ "point", "A Vec3: the coordinates X, Y, Z." ]

    /// `toMultivector` and `ofMultivector` of an object type.
    let private widening (kind: string) (parameter: string) : Authored list =
        [ op
              (kind + ".toMultivector")
              (sprintf "%s as a multivector: %s, and +0.0 at every other index." article[kind] carried[kind])
              (sprintf "What is this %s as a multivector?" (article[kind].Substring 2))
              [ host parameter article[kind] ]
              []
              multivectorResult
              [ "The coefficients are copied, exact." ]
              []
              []
          op
              (kind + ".ofMultivector")
              (sprintf
                  "The %s a multivector holds: %s, copied; every other coefficient is discarded without a test."
                  (article[kind].Substring 2)
                  carried[kind])
              (sprintf "Which %s does this multivector hold?" (article[kind].Substring 2))
              [ mv "m" "the multivector" ]
              []
              (objectResult kind)
              [ "The coefficients are copied, exact; the rest of the multivector is not read, so a multivector that is not of this kind is not refused." ]
              []
              [ "that the multivector was of this kind: nothing is tested" ] ]

    let private normaliseCard (kind: string) (parameter: string) : Authored =
        op
            (kind + ".normalise")
            (sprintf
                "%s with every coefficient divided by its weight, once."
                (article[kind].Substring(0, 1).ToUpperInvariant() + article[kind].Substring 1))
            (sprintf "What is this %s of weight one?" (article[kind].Substring 2))
            [ host parameter article[kind] ]
            divisors
            (objectResult kind)
            [ "Each coefficient is one correctly rounded division by the weight; a weight that is zero or not finite is refused, and a quotient that is a NaN is refused." ]
            []
            []

    /// The weight of a round's or a flat's object.
    let private weightCard (kind: string) (parameter: string) (summary: string) (signed: bool) : Authored =
        op
            (kind + ".weight")
            summary
            (sprintf "What is the weight of this %s?" (article[kind].Substring 2))
            [ host parameter article[kind] ]
            []
            (result
                "The weight."
                [ "value",
                  (if signed then
                       "A signed coefficient."
                   else
                       "A norm, never negative.") ])
            [ (if signed then
                   "The weight is a coefficient read, exact."
               else
                   "The norm is formed scaled by the largest magnitude, so no square overflows or underflows before the root; a norm beyond the largest double is an infinity, and is answered.") ]
            [ "The weight is {result}." ]
            (if signed then
                 [ "the weight as a size: it is signed" ]
             else
                 [])

    let private kindArguments (parameter: string) (kind: string) =
        [ tauArgument; host parameter article[kind] ]

    let private pointCards: Authored list =
        [ op
              "Point.up"
              "The conformal point of a Euclidean point x: n0 + x + ½ x² n-infinity, of weight one, its n-infinity coefficient formed as 0.5 × ((x·x + y·y) + z·z)."
              "What is the conformal point of this Euclidean point?"
              [ host "x" "the Euclidean point, a Vec3" ]
              [ nonFiniteCoordinate ]
              (objectResult "Point")
              [ "A coordinate that is a NaN or an infinity is refused."
                "The squared length is a rounded sum of squares: for a coordinate beyond about 1.34e154 it overflows, and the point is answered with an infinite n-infinity coefficient; below about 1.5e-154 a square is subnormal and rounded, and below about 1.6e-162 it is zero. None of these is refused." ]
              []
              [ "that the point's n-infinity coefficient is exact: it is a rounded sum of squares" ]
          op
              "Point.coordinates"
              "The Euclidean point a conformal point names: its coefficients on e1, e2 and e3, each divided by its weight."
              "Where is this point in Euclidean space?"
              [ host "p" "a point" ]
              divisors
              pointResult
              [ "Each coordinate is one correctly rounded division by the weight; a weight that is zero or not finite is refused. A quotient beyond the largest double is an infinity, and is answered." ]
              [ "The point is at {result}." ]
              []
          weightCard "Point" "p" "The weight of a point: its coefficient on n0, a signed number and not a norm." true
          normaliseCard "Point" "p" ]
        @ widening "Point" "p"

    let private pointPairCards: Authored list =
        [ op
              "PointPair.through"
              "The point pair P ∧ Q through two points, in that order."
              "Which point pair do these two points make?"
              [ host "p" "the first point"; host "q" "the second point" ]
              []
              (objectResult "PointPair")
              [ folds ]
              []
              []
          weightCard
              "PointPair"
              "x"
              "The weight of a point pair: the norm of its coefficients on n0∧e1, n0∧e2 and n0∧e3; never negative."
              false
          normaliseCard "PointPair" "x"
          op
              "PointPair.centre"
              "The centre of a point pair: the point ⟨(X n∞) X⟩₁, read as a point is."
              "Where is the centre of this point pair?"
              [ host "x" "a point pair" ]
              divisors
              pointResult
              [ checkedFolds
                "The read divides by the weight of the vector formed; a weight that is zero or not finite is refused."
                quadraticLimit ]
              [ "The centre is at {result}." ]
              []
          op
              "PointPair.squaredRadius"
              "The squared radius −(X ∗ X̃) / (W ∗ W̃), W = n∞ ⌋ X: a quarter of the squared distance between the two points, negative for an imaginary pair."
              "What is the squared radius of this point pair?"
              [ host "x" "a point pair" ]
              divisors
              (result "The squared radius." [ "value", "A squared length, negative for an imaginary pair." ])
              [ checkedFolds
                "A divisor that is zero or not finite is refused."
                quadraticLimit ]
              [ "The squared radius is {result}." ]
              [ "the squared radius as a radius: take its root where it is positive" ]
          op
              "PointPair.points"
              "The two points of a pair, decided by the squared radius against tau (a squared length) before any root is taken: two real points where it is above tau, the centre where it is within tau, and the centre with the squared radius where it is below −tau."
              "What are the points of this point pair?"
              (kindArguments "x" "PointPair")
              (invalidThreshold :: divisors)
              (result
                  "The points."
                  [ "kind", "Real, Tangent or Imaginary."
                    "points",
                    "Two points for Real; the centre, a Vec3, for Tangent; the centre and the squared radius for Imaginary." ])
              [ checkedFolds
                "At tau = 0 the signs of the squared radius's numerator and divisor decide and no quotient is formed; what an imaginary pair carries is still the quotient, which can then be zero."
                quadraticLimit ]
              []
              [ "a pair within tau as two points: it is answered as its centre" ]
          op
              "PointPair.kind"
              "What kind of blade a point pair is, by the norms of its groups of coefficients against tau (in coefficient units) and, for a round, its squared radius against tau: a round with its reality, a flat point, a pair at infinity, the zero blade or no object."
              "What kind of point pair is this?"
              (kindArguments "x" "PointPair")
              (invalidThreshold :: divisors)
              (result
                  "The kind."
                  [ "kind",
                    "Round (Real, Tangent or Imaginary), FlatPoint with its point, AtInfinity, Zero or NoObject." ])
              [ "A coefficient that is a NaN answers NoObject; a flat point's point is read as a line's nearest point is, and refused as it is."
                quadraticLimit ]
              []
              [] ]
        @ widening "PointPair" "x"

    let private lineCards: Authored list =
        [ op
              "Line.through"
              "The line P ∧ Q ∧ n∞ through two points: its direction is q − p, times the two weights."
              "Which line passes through these two points?"
              [ host "p" "the first point"; host "q" "the second point" ]
              []
              (objectResult "Line")
              [ folds ]
              []
              [ "the line as of weight one: its weight is the points' distance times their weights" ]
          op
              "Line.ofPointDirection"
              "The line through a point with a direction, of weight one: the direction divided by its norm, one division for each component."
              "Which line passes through this point in this direction?"
              [ host "p" "the point, a Vec3"
                host "d" "the direction, a Vec3, of any length" ]
              [ nonFiniteCoordinate; zeroDirection; nonFiniteDirection; notANumber ]
              (objectResult "Line")
              [ "The point is refused before the direction. The direction's norm is formed scaled, so its squares do not overflow before the root."
                checkedFolds ]
              []
              []
          weightCard "Line" "x" "The weight of a line: the norm of its direction; never negative." false
          normaliseCard "Line" "x"
          op
              "Line.direction"
              "The direction of a line: its coefficients on n0∧e1∧n∞, n0∧e2∧n∞ and n0∧e3∧n∞ (indices 18, 20 and 21), read and not divided by the weight."
              "In which direction does this line run?"
              [ host "x" "a line" ]
              []
              (result "The direction." [ "direction", "A Vec3: the direction times the line's weight." ])
              [ "The coefficients are copied, exact." ]
              [ "The line runs along {result}." ]
              [ "the direction as a unit vector: it carries the line's weight" ]
          op
              "Line.moment"
              "The moment p ∧ d of a line: its coefficients on e1∧e2∧n∞, e1∧e3∧n∞ and e2∧e3∧n∞, read. Three bivector coefficients, and not a vector."
              "What is the moment of this line?"
              [ host "x" "a line" ]
              []
              (result
                  "The moment."
                  [ "moment", "Three bivector coefficients, on e1^e2, e1^e3 and e2^e3, in that order." ])
              [ "The coefficients are copied, exact." ]
              []
              [ "the moment as a vector or a point: it is a bivector" ]
          op
              "Line.nearestPoint"
              "The point of a line nearest the origin: the coordinates of the vector ⟨(n0 ⌋ X) X⁻¹⟩₁."
              "Which point of this line is nearest the origin?"
              [ host "x" "a line" ]
              divisors
              pointResult
              [ checkedFolds
                "A coordinate that overflows is an infinity, and is answered: the point is not refused for it."
                quadraticLimit ]
              [ "The nearest point is {result}." ]
              []
          op
              "Line.kind"
              "What kind of blade a line is, by the norms of its groups of coefficients against tau: a flat, a line at infinity, the zero blade or no object."
              "What kind of line is this?"
              (kindArguments "x" "Line")
              [ invalidThreshold ]
              (result "The kind." [ "kind", "Flat, AtInfinity, Zero or NoObject." ])
              [ "A coefficient that is a NaN answers NoObject." ]
              []
              []
          op
              "Line.meet"
              "What two lines meet in: a point where they are skew, the point pair within their plane where they lie in one, or the same line. Their meet in the whole space is the zero blade unless they are skew, so two lines of one plane are met within it."
              "Where do these two lines meet?"
              [ tauArgument; host "first" "the first line"; host "second" "the second line" ]
              [ invalidThreshold
                nonFiniteCoordinate
                zeroDivisor
                nonFiniteDivisor
                notANumber ]
              (result "The meet." [ "meet", "Skew with a point, Within with a point pair, or SameLine." ])
              [ checkedFolds
                "Each test of the zero blade is made against tau. Refused as its parts are: where the second line's nearest point has a coordinate that overflows, it is refused NonFiniteCoordinate, as Point.up refuses one."
                "Two skew lines meet in the whole space, with no divisor. Two lines of one plane are met within it, through the second line's nearest point and the inverse of their plane, and the call is limited as Line.nearestPoint is: refused ZeroDivisor below about 1.6e-162 in the lines' coefficients and NonFiniteDivisor above about 1.3e154." ]
              []
              []
          op
              "Line.meetPlane"
              "The meet of a line with a plane: the flat point where it crosses, a blade at infinity where it is parallel, the zero blade where it lies in the plane."
              "Where does this line cross this plane?"
              [ host "x" "the line"; host "plane" "the plane" ]
              []
              (objectResult "PointPair")
              [ folds ]
              []
              []
          op
              "Line.meetSphere"
              "The meet of a line with a sphere: a point pair whose two points run along the line's direction, imaginary where the line misses the sphere."
              "Where does this line meet this sphere?"
              [ host "x" "the line"; host "sphere" "the sphere" ]
              []
              (objectResult "PointPair")
              [ folds; "PointPair.points reads the pair's two points." ]
              []
              [] ]
        @ widening "Line" "x"

    let private roundCentre (kind: string) =
        op
            (kind + ".centre")
            (sprintf "The centre of %s: the point ⟨(X n∞) X⟩₁, read as a point is." article[kind])
            (sprintf "Where is the centre of this %s?" (article[kind].Substring 2))
            [ host "x" article[kind] ]
            divisors
            pointResult
            [ checkedFolds
              "The read divides by the weight of the vector formed; a weight that is zero or not finite is refused."
              quadraticLimit ]
            [ "The centre is at {result}." ]
            []

    let private roundSquaredRadius (kind: string) (summary: string) =
        op
            (kind + ".squaredRadius")
            summary
            (sprintf "What is the squared radius of this %s?" (article[kind].Substring 2))
            [ host "x" article[kind] ]
            divisors
            (result "The squared radius." [ "value", "A squared length, negative for an imaginary round." ])
            [ checkedFolds
              "A divisor that is zero or not finite is refused."
              quadraticLimit ]
            [ "The squared radius is {result}." ]
            [ "the squared radius as a radius: take its root where it is positive" ]

    let private roundKind (kind: string) (flat: string) =
        op
            (kind + ".kind")
            (sprintf
                "What kind of blade %s is, by the norms of its groups of coefficients against tau and, for a round, its squared radius against tau."
                article[kind])
            (sprintf "What kind of %s is this?" (article[kind].Substring 2))
            (kindArguments "x" kind)
            (invalidThreshold :: divisors)
            (result
                "The kind."
                [ "kind",
                  sprintf "Round (Real, Tangent or Imaginary), Flat with its %s, AtInfinity, Zero or NoObject." flat ])
            [ "A coefficient that is a NaN answers NoObject; a round's reality is decided as PointPair.points decides it."
              quadraticLimit ]
            []
            []

    /// The divisor of a point's statistic against an object, and the sizes at which the check on it
    /// refuses: the product of the point's weight and the object's, formed once as a check (D1000010.1).
    let private weightCheck (kind: string) : string =
        let factor, lower, upper =
            match kind with
            | "Circle" -> "the squared weight of the circle's plane", "1.4e-108", "5.6e102"
            | "Plane" -> "the norm of the plane's normal", "1.6e-162", "1.3e154"
            | _ -> "the sphere's weight", "1.6e-162", "1.3e154"

        sprintf
            "The divisor is the point's weight times %s, and that product is formed once as a check: where it underflows to zero the call is refused ZeroDivisor, and where it overflows NonFiniteDivisor, though each factor is finite and not zero. For a point and %s of one weight w that is w below about %s or above about %s. Within those sizes the numerator, a product of the weights, can be subnormal for small weights, and the answer formed from it can then lose accuracy."
            factor
            article[kind]
            lower
            upper

    /// A point's statistic against an object: a power or a signed distance.
    let private statistic (operation: string) (summary: string) (answers: string) (what: string) =
        let kind = operation.Substring(0, operation.IndexOf '.')

        op
            operation
            summary
            answers
            [ host "p" "the point"; host "x" article[kind] ]
            divisors
            (result "The statistic." [ "value", what ])
            [ "The numerator is a fold of rounded products and sums, divided by each factor of the divisor in turn; a quotient that underflows is zero, and is answered."
              weightCheck kind ]
            [ "The value is {result}." ]
            []

    /// Which side of an object a point is on.
    let private sideCard (operation: string) (summary: string) (answers: string) (sides: string) =
        let kind = operation.Substring(0, operation.IndexOf '.')

        op
            operation
            summary
            answers
            [ tauArgument; host "p" "the point"; host "x" article[kind] ]
            (invalidThreshold :: divisors)
            (result "The side." [ "side", sides ])
            [ "The statistic is compared with tau; at tau = 0 the signs of its numerator and divisor decide and no quotient is formed."
              weightCheck kind ]
            [ "The point is {result}." ]
            []

    let private circleCards: Authored list =
        [ op
              "Circle.through"
              "The circle P ∧ Q ∧ R through three points, oriented by their order. Three collinear points give a flat, which Circle.kind answers carrying the line."
              "Which circle passes through these three points?"
              [ host "p" "the first point"
                host "q" "the second point"
                host "r" "the third point" ]
              []
              (objectResult "Circle")
              [ folds ]
              []
              []
          op
              "Circle.ofCentreRadiusNormal"
              "The circle with a centre and a radius in the plane through the centre with a normal, counter-clockwise about the normal: the meet of the sphere and the plane."
              "Which circle has this centre, radius and normal?"
              [ host "centre" "the centre, a Vec3"
                call "radius" "The radius, zero or positive."
                host "normal" "the normal, a Vec3, of any length" ]
              [ nonFiniteCoordinate
                nonFiniteRadius
                negativeRadius
                zeroDirection
                nonFiniteDirection
                notANumber ]
              (objectResult "Circle")
              [ "Each parameter is refused in the order it is passed, before anything is computed."
                checkedFolds ]
              []
              []
          weightCard
              "Circle"
              "x"
              "The weight of a circle: the norm of its coefficients on n0∧e1∧e2, n0∧e1∧e3 and n0∧e2∧e3; never negative."
              false
          normaliseCard "Circle" "x"
          roundCentre "Circle"
          roundSquaredRadius
              "Circle"
              "The squared radius of a circle −(X ∗ X̃) / (W ∗ W̃), W = n∞ ⌋ X: negative for the meet of two spheres that do not touch."
          roundKind "Circle" "line"
          op
              "Circle.plane"
              "The plane of a circle, X ∧ n∞. Whether a point is in it is Plane.side, the caller's to ask."
              "Which plane is this circle in?"
              [ host "x" "a circle" ]
              []
              (objectResult "Plane")
              [ folds ]
              []
              []
          statistic
              "Circle.power"
              "A point's power against a circle, for a point in the circle's plane: a squared length, negative inside, whatever the order of the circle's points."
              "What is this point's power against this circle?"
              "A squared length: negative inside, zero on, positive outside."
          sideCard
              "Circle.side"
              "Where a point of a circle's plane is: Inside where its power is below −tau, On within tau, Outside above it."
              "Is this point inside, on or outside this circle?"
              "Inside, On or Outside." ]
        @ widening "Circle" "x"

    let private planeCards: Authored list =
        [ op
              "Plane.through"
              "The plane P ∧ Q ∧ R ∧ n∞ through three points: its normal is (q − p) × (r − p), times the three weights."
              "Which plane passes through these three points?"
              [ host "p" "the first point"
                host "q" "the second point"
                host "r" "the third point" ]
              []
              (objectResult "Plane")
              [ folds ]
              []
              []
          op
              "Plane.ofNormalDistance"
              "The plane with a normal at a distance from the origin along it, of weight one: the normal divided by its norm first."
              "Which plane has this normal and distance?"
              [ host "normal" "the normal, a Vec3, of any length"
                call "distance" "The signed distance from the origin along the normal." ]
              [ zeroDirection; nonFiniteDirection; nonFiniteDistance ]
              (objectResult "Plane")
              [ "The normal's norm is formed scaled, so its squares do not overflow before the root." ]
              []
              []
          weightCard "Plane" "x" "The weight of a plane: the norm of its normal; never negative." false
          normaliseCard "Plane" "x"
          op
              "Plane.normal"
              "The normal of a plane: the Euclidean part of its vector, read. It is the unit normal times the weight."
              "What is the normal of this plane?"
              [ host "x" "a plane" ]
              []
              (result "The normal." [ "normal", "A Vec3: the unit normal times the plane's weight." ])
              [ "The coefficients are copied, exact." ]
              [ "The normal is {result}." ]
              [ "the normal as a unit vector: it carries the plane's weight" ]
          op
              "Plane.distance"
              "The distance of a plane from the origin along its normal, times its weight: the n-infinity coefficient of its vector, read."
              "How far is this plane from the origin?"
              [ host "x" "a plane" ]
              []
              (result "The distance." [ "value", "The distance times the plane's weight." ])
              [ "The coefficient is copied, exact." ]
              [ "The distance is {result}." ]
              [ "the distance as a length unless the plane is of weight one" ]
          op
              "Plane.nearestPoint"
              "The point of a plane nearest the origin: the coordinates of the vector ⟨(n0 ⌋ X) X⁻¹⟩₁."
              "Which point of this plane is nearest the origin?"
              [ host "x" "a plane" ]
              divisors
              pointResult
              [ checkedFolds; quadraticLimit ]
              [ "The nearest point is {result}." ]
              []
          op
              "Plane.kind"
              "What kind of blade a plane is, by the norms of its groups of coefficients against tau: a flat, a plane at infinity, the zero blade or no object."
              "What kind of plane is this?"
              (kindArguments "x" "Plane")
              [ invalidThreshold ]
              (result "The kind." [ "kind", "Flat, AtInfinity, Zero or NoObject." ])
              [ "A coefficient that is a NaN answers NoObject." ]
              []
              []
          op
              "Plane.meet"
              "The meet of two planes: their line, a blade at infinity where they are parallel, the zero blade where they are one plane."
              "Where do these two planes meet?"
              [ host "first" "the first plane"; host "second" "the second plane" ]
              []
              (objectResult "Line")
              [ folds ]
              []
              []
          statistic
              "Plane.signedDistance"
              "A point's signed distance from a plane: a length, positive on the side the normal points to."
              "How far is this point from this plane, and on which side?"
              "A length, positive on the normal's side."
          sideCard
              "Plane.side"
              "Where a point is against a plane: Negative where its signed distance is below −tau, On within tau, Positive above it."
              "On which side of this plane is this point?"
              "Negative, On or Positive." ]
        @ widening "Plane" "x"

    let private sphereCards: Authored list =
        [ op
              "Sphere.through"
              "The sphere P ∧ Q ∧ R ∧ S through four points: its weight is det [q − p, r − p, s − p], times the four weights. Four coplanar points give a flat, which Sphere.kind answers carrying the plane."
              "Which sphere passes through these four points?"
              [ host "p" "the first point"
                host "q" "the second point"
                host "r" "the third point"
                host "s" "the fourth point" ]
              []
              (objectResult "Sphere")
              [ folds ]
              []
              []
          op
              "Sphere.ofCentreRadius"
              "The sphere with a centre and a radius, of weight one; half the squared radius is 0.5 × (r × r)."
              "Which sphere has this centre and radius?"
              [ host "centre" "the centre, a Vec3"
                call "radius" "The radius, zero or positive." ]
              [ nonFiniteCoordinate; nonFiniteRadius; negativeRadius; notANumber ]
              (objectResult "Sphere")
              [ "The centre is refused before the radius."
                "The squared radius and the centre's squared length are rounded: beyond about 1.34e154 a square overflows and the sphere is answered with an infinite coefficient, and where both overflow they cancel and the sphere is refused NotANumber." ]
              []
              []
          weightCard
              "Sphere"
              "x"
              "The weight of a sphere: its coefficient on n0∧e1∧e2∧e3, a signed number and not a norm."
              true
          normaliseCard "Sphere" "x"
          roundCentre "Sphere"
          roundSquaredRadius "Sphere" "The squared radius of a sphere −(X ∗ X̃) / (W ∗ W̃), W = n∞ ⌋ X."
          roundKind "Sphere" "plane"
          op
              "Sphere.meet"
              "The meet of two spheres: their circle, of negative squared radius where they do not touch."
              "Where do these two spheres meet?"
              [ host "first" "the first sphere"; host "second" "the second sphere" ]
              []
              (objectResult "Circle")
              [ folds ]
              []
              []
          op
              "Sphere.meetPlane"
              "The meet of a sphere with a plane: their circle."
              "Where does this sphere meet this plane?"
              [ host "x" "the sphere"; host "plane" "the plane" ]
              []
              (objectResult "Circle")
              [ folds ]
              []
              []
          statistic
              "Sphere.power"
              "A point's power against a sphere, |x − c|² − r²: a squared length. A power that is zero is -0.0 over a positive divisor."
              "What is this point's power against this sphere?"
              "A squared length: negative inside, zero on, positive outside."
          sideCard
              "Sphere.side"
              "Where a point is against a sphere: Inside where its power is below −tau, On within tau, Outside above it."
              "Is this point inside, on or outside this sphere?"
              "Inside, On or Outside." ]
        @ widening "Sphere" "x"

    // ---- the versors ---------------------------------------------------------------------------------

    let private versorCarried =
        [ "Rotor", "the rotor's scalar and its coefficients on e1∧e2, e1∧e3 and e2∧e3"
          "Translator", "the translator's scalar and its coefficients on e1∧n∞, e2∧n∞ and e3∧n∞"
          "Motor",
          "the motor's eight coefficients: the scalar, the six bivectors e1∧e2, e1∧e3, e1∧n∞, e2∧e3, e2∧n∞, e3∧n∞ and e1∧e2∧e3∧n∞"
          "Dilator", "the dilator's scalar and its coefficients on n0∧n∞, e1∧n∞, e2∧n∞ and e3∧n∞"
          "Reflection", "the reflection's vector: its coefficients on e1, e2, e3 and n-infinity" ]
        |> Map.ofList

    let private versorArticle =
        [ "Rotor", "a rotor"
          "Translator", "a translator"
          "Motor", "a motor"
          "Dilator", "a dilator"
          "Reflection", "a reflection" ]
        |> Map.ofList

    let private versorResult (kind: string) =
        result "The versor." [ "coefficients", versorCarried[kind] ]

    let private objects = [ "Point"; "PointPair"; "Line"; "Circle"; "Plane"; "Sphere" ]

    /// `applyTo…` of a versor to each object type.
    let private applications (kind: string) : Authored list =
        [ for o in objects ->
              op
                  (sprintf "%s.applyTo%s" kind o)
                  (if kind = "Reflection" then
                       sprintf
                           "A reflection applied to %s: the sandwich π X̂ π, copied into the object's type. Nothing is normalised."
                           article[o]
                   else
                       sprintf
                           "%s applied to %s: the sandwich (V X) Ṽ, copied into the object's type. Nothing is normalised."
                           (versorArticle[kind].Substring(0, 1).ToUpperInvariant()
                            + versorArticle[kind].Substring 1)
                           article[o])
                  (sprintf
                      "Where does this %s carry this %s?"
                      (versorArticle[kind].Substring 2)
                      (article[o].Substring 2))
                  [ host "v" versorArticle[kind]; host "x" article[o] ]
                  []
                  (objectResult o)
                  [ folds
                    "Nothing is normalised: a versor that is not of unit norm scales the object's weight." ]
                  []
                  [ "the object as normalised" ] ]

    let private composeCard (kind: string) (answer: string) =
        op
            (kind + ".compose")
            (if kind = "Reflection" then
                 "The product B A of two reflections, which applies a first: a motor."
             else
                 "The product B A of two versors, which applies a first.")
            (sprintf
                "What single %s does this one followed by that one make?"
                (if kind = "Reflection" then
                     "motion"
                 else
                     versorArticle[kind].Substring 2))
            [ host "b" ("the second " + versorArticle[kind].Substring 2 + ", applied after a")
              host "a" ("the first " + versorArticle[kind].Substring 2) ]
            []
            (versorResult answer)
            [ folds ]
            []
            [ "the product as normalised" ]

    let private toMatrixCard (kind: string) =
        op
            (kind + ".toMatrix")
            (sprintf
                "The similarity x ↦ s R x + t %s names, as a Mat4 of Fuaran.Compute.VectorAlgebra (column vectors, the matrix acting on the left, its entries column by column): the images of e1, e2, e3 and of the origin, each divided by the weight of the origin's image; the last row is 0 0 0 1."
                versorArticle[kind])
            (sprintf "What matrix does this %s name?" (versorArticle[kind].Substring 2))
            [ host "v" versorArticle[kind] ]
            divisors
            (result "The matrix." [ "matrix", "A Mat4, its entries column by column." ])
            [ checkedFolds
              "The origin image's weight is refused where it is zero or not finite."
              quadraticLimit
              "A caller that wants Fuaran.Compute.LinearAlgebra's Matrix writes the sixteen entries out with Mat4.toArray and reads them in column by column; neither package references the other." ]
            []
            []

    let private versorNormalise (kind: string) =
        op
            (kind + ".normalise")
            "Every coefficient divided by √(V ∗ Ṽ), once."
            (sprintf "What is this %s of unit norm?" (versorArticle[kind].Substring 2))
            [ host "v" versorArticle[kind] ]
            [ zeroDivisor; nonFiniteDivisor; negativeSquaredNorm; notANumber ]
            (versorResult kind)
            [ "V ∗ Ṽ is refused where it is zero, not finite or negative; each quotient is one correctly rounded division."
              quadraticLimit ]
            []
            []

    let private versorWidening (kind: string) : Authored list =
        [ op
              (kind + ".toMultivector")
              (sprintf
                  "%s as a multivector: the coefficients it does not carry are +0.0."
                  (versorArticle[kind].Substring(0, 1).ToUpperInvariant()
                   + versorArticle[kind].Substring 1))
              (sprintf "What is this %s as a multivector?" (versorArticle[kind].Substring 2))
              [ host "v" versorArticle[kind] ]
              []
              multivectorResult
              [ "The coefficients are copied, exact." ]
              []
              []
          op
              (kind + ".ofMultivector")
              (sprintf
                  "The %s a multivector holds: %s, copied; the rest is discarded without a test."
                  (versorArticle[kind].Substring 2)
                  versorCarried[kind])
              (sprintf "Which %s does this multivector hold?" (versorArticle[kind].Substring 2))
              [ mv "m" "the multivector" ]
              []
              (versorResult kind)
              [ "The coefficients are copied, exact; nothing tests that the multivector is a versor." ]
              []
              [ "that the multivector was a versor: nothing is tested" ] ]

    let private angleArgument =
        call "angle" "The angle in radians, counter-clockwise seen from the axis's tip."

    /// The bivector of `Rotor.exp` and `Motor.exp`: a tuple of three floats, which compiles to three
    /// parameters named `bivector_0` to `bivector_2`. The format admits no underscore in an argument's
    /// name, so the host supplies the three coefficients (D1000010.1).
    let private bivectorArguments =
        [ host "bivector_0" "the bivector's coefficient on e1^e2"
          host "bivector_1" "the bivector's coefficient on e1^e3"
          host "bivector_2" "the bivector's coefficient on e2^e3" ]

    let private pinnedTrig =
        "The sine and cosine are Fuaran.Compute.Elementary's pinned sinCos, asked once: the same bits on every host, measured within one unit in the last place of the true value; correct rounding is not claimed."

    let private rotorCards: Authored list =
        [ op
              "Rotor.ofAxisAngle"
              "The rotor by an angle about an axis through the origin, counter-clockwise seen from the axis's tip: cos ½θ − sin ½θ (â I₃), the axis divided by its norm first."
              "Which rotor turns by this angle about this axis?"
              [ host "axis" "the axis, a Vec3, of any length"; angleArgument ]
              [ zeroDirection; nonFiniteDirection; nonFiniteAngle; notANumber ]
              (versorResult "Rotor")
              [ pinnedTrig; "The half angle is 0.5 × θ, exact." ]
              []
              [ "the rotor's coefficients as correctly rounded" ]
          op
              "Rotor.exp"
              "The exponential of a Euclidean bivector: cos φ + (sin φ / φ) B with φ = |B|, and 1 + B at φ = 0. The rotor about â by θ is exp (−½θ â I₃)."
              "Which rotor is the exponential of this bivector?"
              bivectorArguments
              [ nonFiniteBivector; notANumber ]
              (versorResult "Rotor")
              [ pinnedTrig
                "The norm φ is formed scaled by the largest magnitude, so no square overflows before the root; a norm beyond the largest double (coefficients of about 1.3e308 and more) is refused NonFiniteBivector." ]
              []
              [ "the rotor's coefficients as correctly rounded" ]
          op
              "Rotor.log"
              "The logarithm of a rotor, as the bivector's three coefficients: (φ / |B′|) B′ with φ = atan2 |B′| c, so φ lies in [0, π]. It never replaces a rotor by its negative to take the shorter way."
              "What is the logarithm of this rotor?"
              [ host "v" "a rotor" ]
              [ notANumber; noRotationPlane ]
              (result "The bivector." [ "bivector", "Three coefficients, on e1^e2, e1^e3 and e2^e3, in that order." ])
              [ "The arc tangent is Fuaran.Compute.Elementary's pinned atan2, asked once: the same bits on every host, measured within one unit in the last place of the true value; correct rounding is not claimed."
                "A rotor holding a NaN is refused NotANumber." ]
              []
              [ "the logarithm as the shorter way round: it follows the rotor's sign" ]
          op
              "Rotor.interpolate"
              "V₁ exp (t log (Ṽ₁ V₂)), formed in that order. It follows the logarithm's branch, so it can go the long way round."
              "Which rotor lies this fraction of the way between these two?"
              [ call "t" "The parameter: 0 is the first rotor, 1 the second."
                host "first" "the first rotor"
                host "second" "the second rotor" ]
              [ nonFiniteParameter; noRotationPlane; nonFiniteBivector; notANumber ]
              (versorResult "Rotor")
              [ "Refused as the logarithm and the exponential it calls are. t times the logarithm's coefficients is a rounded product: where it overflows, the exponential refuses it NonFiniteBivector."
                "A caller who wants the shorter way passes the negative of second where the scalar coefficient of Ṽ₁ V₂ is negative." ]
              []
              [ "the interpolation as the shortest path" ]
          composeCard "Rotor" "Rotor" ]
        @ applications "Rotor"
        @ [ toMatrixCard "Rotor"; versorNormalise "Rotor" ]
        @ versorWidening "Rotor"

    let private translatorCards: Authored list =
        [ op
              "Translator.ofVector"
              "The translator by a vector: 1 − ½ t ∧ n∞, 1 at index 0 and −(0.5 × tᵢ) at indices 12, 14 and 15."
              "Which translator moves by this vector?"
              [ host "t" "the translation, a Vec3" ]
              [ nonFiniteTranslation ]
              (versorResult "Translator")
              [ "Each halving is exact except of a subnormal component whose last bit is set, whose half is rounded to even: the least subnormal's half is zero." ]
              []
              []
          composeCard "Translator" "Translator" ]
        @ applications "Translator"
        @ [ toMatrixCard "Translator"; versorNormalise "Translator" ]
        @ versorWidening "Translator"

    let private matrixRefusals =
        [ refusal
              "InvalidThreshold"
              "the threshold tau is zero or positive and finite"
              "supply a threshold that is not negative, not a NaN and not an infinity; 0 is the exact comparison"
          refusal "NonFiniteEntry" "every entry is finite" "repair the entry that is a NaN or an infinity"
          refusal
              "NotAffine"
              "the last row is 0 0 0 1, compared exactly"
              "the matrix is not an affine map; repair its last row"
          refusal
              "ZeroDivisor"
              "no column's squared length is zero"
              "a column is zero, or its squares underflow (entries below about 1e-150): scale the matrix up first"
          refusal
              "NonFiniteDivisor"
              "every column's squared length is within the range of the doubles"
              "the squares overflow (entries above about 1e150): scale the matrix down first"
          refusal
              "NotOneLength"
              "the three columns are of one length within tau"
              "the matrix is not a similarity; the refusal carries the statistic that failed"
          refusal
              "NotOrthogonal"
              "the three columns are orthogonal within tau"
              "the matrix is not a similarity; the refusal carries the cosine that failed"
          refusal
              "ReversesOrientation"
              "the three columns do not reverse orientation"
              "the matrix reflects; read it as a reflection composed with a motor instead"
          refusal "NotANumber" "the answer holds no NaN" "the arithmetic overflowed into a NaN; scale the matrix" ]

    let private motorCards: Authored list =
        [ op
              "Motor.ofRotorTranslator"
              "The motor T R: the rotation first and then the translation."
              "Which motor rotates by this rotor and then translates by this translator?"
              [ host "rotor" "the rotor"; host "translator" "the translator" ]
              []
              (versorResult "Motor")
              [ folds ]
              []
              []
          op
              "Motor.ofRotor"
              "A rotor as a motor, by widening."
              "What is this rotor as a motor?"
              [ host "rotor" "the rotor" ]
              []
              (versorResult "Motor")
              [ "The coefficients are copied, exact." ]
              []
              []
          op
              "Motor.ofTranslator"
              "A translator as a motor, by widening."
              "What is this translator as a motor?"
              [ host "translator" "the translator" ]
              []
              (versorResult "Motor")
              [ "The coefficients are copied, exact." ]
              []
              []
          op
              "Motor.ofScrew"
              "The screw about the axis through a point with a direction, by an angle and by a distance along it: T_(d û) ((T_p R) T̃_p), the direction divided by its norm first and the point used as it is given."
              "Which motor screws by this angle and distance about this axis?"
              [ host "point" "a point of the axis, a Vec3"
                host "direction" "the axis's direction, a Vec3, of any length"
                angleArgument
                call "distance" "The distance along the axis." ]
              [ nonFiniteCoordinate
                zeroDirection
                nonFiniteDirection
                nonFiniteAngle
                nonFiniteDistance
                notANumber ]
              (versorResult "Motor")
              [ pinnedTrig; checkedFolds ]
              []
              [ "the motor's coefficients as correctly rounded" ]
          op
              "Motor.ofLine"
              "The screw about a line: its direction divided by its weight, and its point nearest the origin."
              "Which motor screws by this angle and distance about this line?"
              [ host "line" "the axis, a line"
                angleArgument
                call "distance" "The distance along the line." ]
              [ zeroDivisor
                nonFiniteDivisor
                nonFiniteAngle
                nonFiniteDistance
                nonFiniteCoordinate
                notANumber ]
              (versorResult "Motor")
              [ pinnedTrig
                "The line's weight is refused where it is zero or not finite; a nearest point whose coordinate overflows is refused NonFiniteCoordinate."
                quadraticLimit ]
              []
              [ "the motor's coefficients as correctly rounded" ]
          op
              "Motor.exp"
              "The exponential of B + v ∧ n∞, B the Euclidean bivector and v the vector: (1 + v∥ ∧ n∞)(cos φ + (sin φ / φ)(B + v⊥ ∧ n∞)), v split along the axis of B and across it, and 1 + v ∧ n∞ at φ = 0."
              "Which motor is the exponential of this bivector and vector?"
              (bivectorArguments @ [ host "vector" "the translation part, a Vec3" ])
              [ nonFiniteBivector; nonFiniteTranslation; notANumber ]
              (versorResult "Motor")
              [ pinnedTrig
                "The bivector is refused before the vector; its norm is formed scaled, and a norm beyond the largest double is refused." ]
              []
              [ "the motor's coefficients as correctly rounded" ]
          op
              "Motor.log"
              "The logarithm of a motor, as the bivector's three coefficients and the vector: φ is taken from the rotation's part as a rotor's is, and lies in [0, π]."
              "What is the logarithm of this motor?"
              [ host "v" "a motor" ]
              [ notANumber; noRotationPlane ]
              (result
                  "The bivector and the vector."
                  [ "bivector", "Three coefficients, on e1^e2, e1^e3 and e2^e3, in that order."
                    "vector", "A Vec3: the translation part." ])
              [ "The arc tangent is Fuaran.Compute.Elementary's pinned atan2, asked once: the same bits on every host, measured within one unit in the last place of the true value; correct rounding is not claimed."
                checkedFolds ]
              []
              [ "the logarithm as the shorter way round" ]
          op
              "Motor.interpolate"
              "V₁ exp (t log (Ṽ₁ V₂)), formed in that order. It follows the logarithm's branch."
              "Which motor lies this fraction of the way between these two?"
              [ call "t" "The parameter: 0 is the first motor, 1 the second."
                host "first" "the first motor"
                host "second" "the second motor" ]
              [ nonFiniteParameter
                noRotationPlane
                nonFiniteBivector
                nonFiniteTranslation
                notANumber ]
              (versorResult "Motor")
              [ "Refused as the logarithm and the exponential it calls are. t times the logarithm is a rounded product: where it overflows, the exponential refuses it NonFiniteBivector or NonFiniteTranslation." ]
              []
              [ "the interpolation as the shortest path" ]
          composeCard "Motor" "Motor" ]
        @ applications "Motor"
        @ [ toMatrixCard "Motor"
            op
                "Motor.ofMatrix"
                "A similarity read as a motor and a factor: the dilation by the factor about the origin first, then the motor. The factor is the norm of the first column, and the rotor's scalar part is not negative. A matrix that is not a similarity, or reverses orientation, is refused by name with the measure that failed."
                "Which motion and scale does this matrix name?"
                [ bounded
                      "tau"
                      "The threshold of the tests that the three columns are of one length and orthogonal, in statistics without a unit; 0 is the exact comparison."
                      (Some 0.0)
                      None
                  host "matrix" "the similarity, a Mat4, its entries column by column" ]
                matrixRefusals
                (result
                    "The motor and the factor."
                    [ "motor", versorCarried["Motor"]; "factor", "The scale, positive." ])
                [ "The last row is compared exactly."
                  "The columns' squared lengths are plain sums of squares, so a matrix whose entries are below about 1e-150 or above about 1e150 is scaled first by its caller: a rotation scaled by 2^-519 is read and by 2^511 is read; by 2^-530 the squares are subnormal and the refusal's name can fail to describe the matrix, by 2^-537 it is refused ZeroDivisor, and by 2^512 NonFiniteDivisor."
                  "Where the statistics are within tau the reading is accepted: a matrix accepted under a positive tau is not exactly a similarity." ]
                []
                [ "a matrix refused for scale as not a similarity: rescale it and ask again" ]
            versorNormalise "Motor" ]
        @ versorWidening "Motor"

    let private factorArgument = call "factor" "The scale factor, positive."

    let private dilatorCards: Authored list =
        [ op
              "Dilator.ofFactor"
              "The dilator by a factor about the origin: r = √s, q = 2 × r, then (s + 1) / q at index 0 and (s − 1) / q at index 9."
              "Which dilator scales by this factor about the origin?"
              [ factorArgument ]
              [ nonFiniteFactor; nonPositiveFactor; notANumber ]
              (versorResult "Dilator")
              [ "The root r = √s is correctly rounded and q = 2 × r is exact; s + 1 and s − 1 are each rounded (s − 1 is exact for s from 0.5 to 2), and each quotient is a correctly rounded division of those rounded values. So a coefficient need not be the correctly rounded value of (s ± 1) / (2√s): for s = 1.3266674755718648 the coefficient at index 0 is 1.0100044381337678, where that value is 1.0100044381337676." ]
              []
              []
          op
              "Dilator.ofCentreFactor"
              "The dilator by a factor about a centre: (T_c D₀) T̃_c."
              "Which dilator scales by this factor about this centre?"
              [ host "centre" "the centre, a Vec3"; factorArgument ]
              [ nonFiniteCoordinate; nonFiniteFactor; nonPositiveFactor; notANumber ]
              (versorResult "Dilator")
              [ "The centre is refused before the factor."; checkedFolds ]
              []
              []
          composeCard "Dilator" "Dilator" ]
        @ applications "Dilator"
        @ [ toMatrixCard "Dilator"; versorNormalise "Dilator" ]
        @ versorWidening "Dilator"

    let private reflectionCards: Authored list =
        [ op
              "Reflection.ofNormalDistance"
              "The reflection in the plane with a normal at a distance from the origin along it: the vector n̂ + δ n∞, the normal divided by its norm first."
              "Which reflection mirrors in this plane?"
              [ host "normal" "the plane's normal, a Vec3, of any length"
                call "distance" "The plane's signed distance from the origin along the normal." ]
              [ zeroDirection; nonFiniteDirection; nonFiniteDistance ]
              (versorResult "Reflection")
              [ "The normal's norm is formed scaled; each component is one correctly rounded division." ]
              []
              []
          composeCard "Reflection" "Motor" ]
        @ applications "Reflection"
        @ [ versorNormalise "Reflection" ]
        @ versorWidening "Reflection"

    // ---- far from the origin (compute#10 review, D1000010.1 §3) ------------------------------------

    /// What a caller does about it, and what does not help.
    let private farRemedy =
        "Nothing is refused for it. Subtract a nearby origin from the coordinates before building the object, and add it back to the coordinates read; moving a finished round back toward the origin does not recover its radius."

    /// A round built from its centre, met with a flat or a line, and every read and test of a round.
    let private farRound =
        "Far from the origin a round loses its radius. A conformal point holds half its squared distance from the origin, so the squared radius of a round whose centre is at a distance D from the origin is the difference of numbers near D², and it is off by up to about 1e-15 × D² for a round built from its centre, more for one built through points (for a unit sphere, up to about 1e-9 at D = 1e3, 1e-3 at D = 1e6 and 0.1 at D = 1e7). A radius below about 1e-8 × D can be lost entirely: its square is answered as zero or negative, a pair on it as one point or none, its kind as tangent or imaginary, and a point against it on the wrong side. "
        + farRemedy

    let private farCentre =
        "The centre is read back to ordinary rounding: only the radius is lost."

    /// A versor applied to a round.
    let private farApplied =
        "A versor applied to a round far from the origin, or moving one far from it, leaves the image with the loss of a round at that distance: a conformal point holds half its squared distance from the origin, so the image's squared radius is off by up to about 1e-15 × D², D the larger of the round's distances from the origin before and after (for a unit sphere, up to about 1e-9 at D = 1e3 and 0.1 at D = 1e7). "
        + farRemedy

    /// A dilator applied to a round: the factor enters the bound, and a shrunk image keeps its distance.
    let private farDilated =
        "A versor applied to a round far from the origin, or moving one far from it, leaves the image with the loss of a round at that distance, and a dilation adds its own: a conformal point holds half its squared distance from the origin, so with E the larger of the round's distance from the origin and its distance from the dilation's centre, and s the factor, the image's squared radius is off by up to about 2e-15 × max(1, s²) × E² for s up to 5, and up to about 3e-16 × s³ × E² for s above 5 (measured for factors from 0.001 to 1000, with the centre at the round, at the origin, near it, opposite the round, and 3 and 30 times its distance away). The radius to compare with E is the image's: a factor below one about the round's centre keeps E and shrinks the radius, so it can lose a round that was not lost (a unit sphere at a distance of 1e7 shrunk by 0.01 can have its squared radius off by more than itself). "
        + farRemedy

    /// A round formed as a product of points or of rounds.
    let private farThrough =
        "Far from the origin this round loses its radius faster than one built from its centre: its coefficients are products of its operands' coefficients, among them half their squared distances from the origin, near D², and they cancel to its radius, so for a round of unit size the squared radius is off by about 1e-16 × D³ or more (measured: about 1e-7 at D = 1e3, 1e-4 at D = 1e4 and 0.1 at D = 1e5, where the round is lost; beyond, worse). "
        + farRemedy

    let private farPairCentre =
        "The pair's centre holds better: its centre is off by up to about 1e-16 × D²."

    let private farFlat (what: string) (instead: string) =
        sprintf
            "Far from the origin the %s loses its position: its coefficients are products of the points' coordinates, near D, that cancel to its distance from the origin, so for points about 1 apart and well spread it lies off them by up to about 1e-16 × D² (about 1e-10 at D = 1e3, 1e-4 at D = 1e6 and 0.01 at D = 1e7), and by more for points closer together or nearly in a line. Nothing is refused for it. Subtract a nearby origin from the coordinates first, or build it with %s, which does not lose it."
            what
            instead

    let private farBlade =
        "Joined or met far from the origin, rounds lose their radius as PointPair.through, Circle.through, Sphere.through and Sphere.meet state: for a result of unit size the squared radius is off by about 1e-16 × D³ or more, D the operands' distance from the origin. "
        + farRemedy

    let private farNotRound =
        "a round whose radius is below about 1e-7 of its distance D from the origin, unless a nearby origin is first subtracted from its coordinates: its squared radius is off by up to about 1e-15 × D², a tenth of it or more"

    let private farNotDilated =
        "a dilation whose image has a radius below about 1e-7 of E, the larger of the round's distance from the origin and its distance from the dilation's centre, as a factor below one can leave it, unless a nearby origin is first subtracted from the coordinates: the image's squared radius is off by up to about 2e-15 × max(1, s²) × E² for a factor s up to 5, and up to about 3e-16 × s³ × E² above 5"

    let private farNotThrough =
        "points far from the origin compared with their spacing (beyond about 1e4 for points about 1 apart), unless a nearby origin is first subtracted from their coordinates: the round's squared radius is off by about 1e-16 × D³ or more"

    let private farNotFlat (instead: string) =
        sprintf
            "points far from the origin compared with their spacing (beyond about 1e7 for points about 1 apart), unless a nearby origin is first subtracted from their coordinates: the result lies about 1e-16 × D² or more off them; %s does not lose it"
            instead

    /// The far-from-origin statement of each operation it reaches: the rules it adds and what the card
    /// says does not apply.
    let private far: Map<string, string list * string> =
        [ for o in [ "Sphere.ofCentreRadius"; "Circle.ofCentreRadiusNormal" ] ->
              o, ([ farRound; farCentre ], farNotRound)
          for o in
              [ "Line.meetSphere"
                "Sphere.meetPlane"
                "PointPair.squaredRadius"
                "PointPair.points"
                "PointPair.kind"
                "Circle.squaredRadius"
                "Circle.kind"
                "Circle.power"
                "Circle.side"
                "Sphere.squaredRadius"
                "Sphere.kind"
                "Sphere.power"
                "Sphere.side" ] -> o, ([ farRound ], farNotRound)
          for v in [ "Rotor"; "Translator"; "Motor"; "Dilator"; "Reflection" ] do
              let rule, notFor =
                  if v = "Dilator" then
                      farDilated, farNotDilated
                  else
                      farApplied, farNotRound

              for o in [ "applyToPointPair"; "applyToCircle"; "applyToSphere" ] -> v + "." + o, ([ rule ], notFor)
          for o in [ "Circle.through"; "Sphere.through"; "Sphere.meet" ] -> o, ([ farThrough ], farNotThrough)
          for o in [ "Blade.join"; "Blade.meet"; "Blade.meetWithin" ] -> o, ([ farBlade ], farNotThrough) ]
        @ [ "PointPair.through", ([ farThrough; farPairCentre ], farNotThrough)
            "Plane.through",
            ([ farFlat "plane through three points" "Plane.ofNormalDistance" ], farNotFlat "Plane.ofNormalDistance")
            "Line.through",
            ([ farFlat "line through two points" "Line.ofPointDirection" ], farNotFlat "Line.ofPointDirection") ]
        |> Map.ofList

    let private withFar (a: Authored) : Authored =
        match Map.tryFind a.Operation far with
        | Some(rules, notFor) ->
            { a with
                Applicability =
                    { a.Applicability with
                        DoesNotApply = a.Applicability.DoesNotApply @ [ notFor ] }
                Interpretation =
                    { a.Interpretation with
                        Rules = a.Interpretation.Rules @ rules } }
        | None -> a

    let authored: Authored list =
        multivectorCards
        @ bladeCards
        @ pointCards
        @ pointPairCards
        @ lineCards
        @ circleCards
        @ planeCards
        @ sphereCards
        @ rotorCards
        @ translatorCards
        @ motorCards
        @ dilatorCards
        @ reflectionCards
        |> List.map withFar
