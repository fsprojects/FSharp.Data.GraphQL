/// Default limits on the work that an untrusted document can cause while it is parsed, validated and planned.
[<RequireQualifiedAccess>]
module FSharp.Data.GraphQL.DocumentLimitsDefaults

/// <summary>
/// The maximum nesting depth of a document.
/// <para>
/// The parser counts nested braces, brackets and parentheses outside of strings and comments, before it parses the document.
/// </para>
/// <para>
/// Validation counts nesting once fragment spreads are inlined: every selection set of a field, every inline fragment, every
/// fragment spread, and every list and object of an argument adds one level. The default value and the type of a variable
/// are nested no deeper either.
/// </para>
/// </summary>
[<Literal>]
let MaxNestingDepth = 128

/// <summary>
/// The maximum number of selections that the validation of a document may inline.
/// <para>
/// Fields, inline fragments, fragment spreads, the directives of each of them and of each spread fragment, and the arguments
/// of those directives are counted after fragment spreads are inlined, over all the operations and fragment definitions of the
/// document.
/// </para>
/// <para>
/// The work of validating and planning a document grows with this number, so a higher limit lets a small document
/// keep a server busy for longer.
/// </para>
/// </summary>
[<Literal>]
let MaxRecursiveSelections = 25_000

/// <summary>
/// The default maximum number of fields that planning an operation may put into the selection sets of its plan, which an
/// executor changes with its <c>maxPlannedFields</c> argument.
/// <para>
/// The number of selections of a document does not bound the size of its plan. A field of an interface or a union is planned
/// once for every object type it can be of, and the selections of a field that is selected under type conditions at several
/// levels are merged once for every combination of those conditions: their number doubles with every level. A fragment that is
/// read while planning counts as one more field, as fragments can be read many times and select nothing.
/// </para>
/// <para>
/// Applying the variables of a request to the plan merges the selections that stand under different conditions, and those of
/// the fragments that the variables do not defer, which counts against a limit of its own, of the same size as the one the
/// plan was made with.
/// </para>
/// </summary>
[<Literal>]
let MaxPlannedFields = 250_000

/// <summary>
/// The default maximum number of errors that the validation of a document reports before it stops, which an executor changes
/// with its <c>maxValidationErrors</c> argument.
/// <para>
/// Validation stops once it has found more errors than the limit, and then reports the first ones, up to the limit, followed
/// by an error saying that the validation was aborted. Finding the errors stops as well, not only reporting them.
/// </para>
/// </summary>
[<Literal>]
let MaxValidationErrors = 128
