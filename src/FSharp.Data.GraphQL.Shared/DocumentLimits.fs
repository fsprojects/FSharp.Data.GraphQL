/// Default limits on the work that an untrusted document can cause while it is parsed and validated.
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
/// The default maximum number of errors that the validation of a document reports before it stops, which an executor changes
/// with its <c>maxValidationErrors</c> argument.
/// <para>
/// Validation stops once it has found more errors than the limit, and then reports the first ones, up to the limit, followed
/// by an error saying that the validation was aborted. Finding the errors stops as well, not only reporting them.
/// </para>
/// </summary>
[<Literal>]
let MaxValidationErrors = 128
