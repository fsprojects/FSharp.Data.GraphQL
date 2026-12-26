// The MIT License (MIT)
/// Copyright (c) 2015-Mar 2016 Kevin Thompson @kthompson
// Copyright (c) 2016 Bazinga Technologies Inc

module FSharp.Data.GraphQL.Tests.ParserTests.ParserTests

open System
open Xunit
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Parser
// After Parser, whose internal parsers have the names of some builders, such as field
open FSharp.Data.GraphQL.Tests.ParserTests.Common

[<Fact>]
let ``Parser must parse empty query``() =
    let expected = docN []
    test expected ""

[<Fact>]
let ``Parser must parse empty query with whitespace``() =
    let expected = docN []
    test expected """
  """

[<Fact>]
let ``Parser must parse simple query with single field``() =
    let expected =
        field "uri"
        |> queryWithSelection
        |> doc1
    test expected """{uri}"""

[<Fact>]
let ``Parser must parse simple query with operation identifier, but no operation name``() =
    let expected =
        field "uri"
        |> queryWithSelection
        |> doc1
    test expected """query {uri}"""

[<Fact>]
let ``Parser must parse simple query with single field with whitespace``() =
    let expected =
        field "uri"
        |> queryWithSelection
        |> doc1
    test expected """{
    uri
  }"""

[<Fact>]
let ``Parser must parse simple fields``() =
    let expected =
        [ "uri"; "width"; "height" ]
        |> List.map field
        |> queryWithSelections
        |> doc1
    test expected """{uri,width,height}"""

[<Fact>]
let ``Parser must parse simple fields with whitespace``() =
    let expected =
        [ "uri"; "width"; "height" ]
        |> List.map field
        |> queryWithSelections
        |> doc1
    test expected """{
    uri,
    width,
    height
  }"""

[<Fact>]
let ``Parser must parse simple fields without commas whitespace``() =
    let expected =
        [ "uri"; "width"; "height" ]
        |> List.map field
        |> queryWithSelections
        |> doc1
    test expected """{
    uri
    width
    height
  }"""

[<Fact>]
let ``Parser must parse nested field``() =
    let expected =
        [ "phone"; "name" ]
        |> List.map field
        |> fieldWithNameAndSelections "contact"
        |> queryWithSelection
        |> doc1
    test expected """{
    contact {
      phone,
      name
    }
  }"""

[<Fact>]
let ``Parser must parse nested field no commas``() =
    let expected =
        [ "phone"; "name" ]
        |> List.map field
        |> fieldWithNameAndSelections "contact"
        |> queryWithSelection
        |> doc1
    test expected """{
    contact {
      phone
      name
    }
  }"""

[<Fact>]
let ``Parser must parse nested fields``() =
    let contact =
        [ "phone"; "name" ]
        |> List.map field
        |> fieldWithNameAndSelections "contact"

    let expected =
        [ field "uri"; contact; field "height" ]
        |> queryWithSelections
        |> doc1

    test expected """{
    uri,
    contact {
      phone,
      name
    },
    height
  }"""

[<Fact>]
let ``Parser must parse nested fields no commas``() =
    let contact =
        [ "phone"; "name" ]
        |> List.map field
        |> fieldWithNameAndSelections "contact"

    let expected =
        [ field "uri"; contact; field "height" ]
        |> queryWithSelections
        |> doc1

    test expected """{
    uri
    contact {
      phone
      name
    }
    height
  }"""

[<Fact>]
let ``Parser must parse multi level nested fields``() =
    let profile = field "uri" |> fieldWithNameAndSelection "profile_picture"

    let author =
        [ field "name"; profile ]
        |> fieldWithNameAndSelections "author"

    let expected =
        [ author; field "text" ]
        |> namedQueryWithSelections "Story"
        |> doc1

    test expected """query Story {
        author {
          name,
          profile_picture {
            uri
          }
        },
        text
      }"""

[<Fact>]
let ``Parser must parse GraphQL``() =
    let profile =
        [ field "uri"; field "width"; field "height" ]
        |> fieldWithNameAndArgsAndSelections "profilePicture" [ argInt "size" 50 ]

    let user =
        [ field "id"; field "name"; field "isViewerFriend"; profile ]
        |> fieldWithNameAndArgsAndSelections "user" [ argInt "id" 3500401 ]

    let expected =
        user
        |> queryWithSelection
        |> doc1

    test expected """{
    user(id: 3500401) {
      id,
      name,
      isViewerFriend,
      profilePicture(size: 50)  {
        uri,
        width,
        height
      }
    }
  }"""

[<Fact>]
let ``Parser must parse query with null arguments``() =
    let expected =
        [ field "name" ]
        |> fieldWithNameAndArgsAndSelections "user" [ argNull "id" ]
        |> queryWithSelection
        |> doc1
    test expected """{
    user(id: null) {
      name
    }
  }"""

[<Fact>]
let ``Parser must parse query with quoted arguments``() =
    let expected =
        [ field "id" ]
        |> fieldWithNameAndArgsAndSelections "search" [ argString "query" "the cow said \"moo\"!" ]
        |> queryWithSelection
        |> doc1
    test expected """{
    search(query: "the cow said \"moo\"!") {
      id
    }
  }"""

[<Fact>]
let ``Parser must parse query with single-quoted arguments``() =
    let expected =
        [ field "id" ]
        |> fieldWithNameAndArgsAndSelections "search" [ argString "query" "It's working!" ]
        |> queryWithSelection
        |> doc1
    test expected """{
    search(query: "It's working!") {
      id
    }
  }"""

[<Fact>]
let ``Parser must parse query with arguments``() =
    let expected =
        [ field "name" ]
        |> fieldWithNameAndArgsAndSelections "user" [ argInt "id" 4 ]
        |> queryWithSelection
        |> doc1
    test expected """{
      user(id: 4) {
        name
      }
  }"""

[<Fact>]
let ``Parser must parse query with arguments 1``() =
    let expected =
        [ field "id"; field "name"; fieldWithNameAndArgs "profilePic" [ argInt "size" 100 ] ]
        |> fieldWithNameAndArgsAndSelections "user" [ argInt "id" 4 ]
        |> queryWithSelection
        |> doc1
    test expected """{
      user(id: 4) {
        id
        name
        profilePic(size: 100)
      }
    }"""

let private queryWithArgumentValue value =
    fieldWithNameAndArgs "rate" [ arg "by" value ]
    |> queryWithSelection
    |> doc1

[<Theory>]
[<InlineData("0", 0)>]
[<InlineData("-0", 0)>]
[<InlineData("120", 120)>]
[<InlineData("-120", -120)>]
[<InlineData("9223372036854775807", Int64.MaxValue)>]
[<InlineData("-9223372036854775808", Int64.MinValue)>]
let ``Parser must parse integers`` (literal : string) (expected : int64) =
    test (queryWithArgumentValue (IntValue expected)) $"{{ rate(by: %s{literal}) }}"

let floats : TheoryData<string, float> =
    TheoryData<string, float> [|
        struct ("1.5", 1.5)
        struct ("-1.5", -1.5)
        struct ("-0.5", -0.5)
        struct ("1e3", 1000.0)
        struct ("1E+3", 1000.0)
        struct ("1.5e7", 15000000.0)
        struct ("1.5E-07", 0.00000015)
        struct ("-0.5e1", -5.0)
        struct ("1.7976931348623157e308", Double.MaxValue)
        struct ("-1.7976931348623157E+308", Double.MinValue)
        struct ("1e-400", 0.0)
    |]

[<Theory>]
[<MemberData(nameof floats)>]
let ``Parser must parse floats`` (literal : string) (expected : float) =
    test (queryWithArgumentValue (FloatValue expected)) $"{{ rate(by: %s{literal}) }}"

[<Theory>]
[<InlineData "9223372036854775808">]
[<InlineData "-9223372036854775809">]
let ``Parser must reject integers out of the 64-bit range`` (literal : string) =
    // The grammar of GraphQL does not limit the size of a number. This parser does, as its syntax tree holds 64-bit numbers
    let query = $"{{ rate(by: %s{literal}) }}"
    let message = tryParse query |> wantError
    Assert.Contains ($"The integer %s{literal} is out of the range of 64-bit integers.", message, StringComparison.Ordinal)
    Assert.Throws<FormatException> (fun () -> parse query |> ignore)
    |> ignore

[<Theory>]
[<InlineData "1e400">]
[<InlineData "-1e400">]
[<InlineData "1.5e400">]
[<InlineData "-1.5E+400">]
let ``Parser must reject floats out of the 64-bit range`` (literal : string) =
    let message = tryParse $"{{ rate(by: %s{literal}) }}" |> wantError
    Assert.Contains ($"The float %s{literal} is out of the range of 64-bit floating-point numbers.", message, StringComparison.Ordinal)

[<Theory>]
[<InlineData "-">]
[<InlineData "01">]
[<InlineData "1.">]
[<InlineData "1.5e">]
let ``Parser must reject malformed numbers`` (literal : string) =
    Assert.Throws<FormatException> (fun () -> parse $"{{ rate(by: %s{literal}) }}" |> ignore)
    |> ignore

// The Unicode line (U+2028) and paragraph (U+2029) separators are not line terminators in GraphQL.
// The tests build them from their codes because Fantomas would write an escape of them out as the raw character.

[<Theory>]
[<InlineData(0x2028)>]
[<InlineData(0x2029)>]
let ``Parser must not end a comment at a Unicode line or paragraph separator`` (separator : int) =
    let expected = field "a" |> queryWithSelection |> doc1
    test expected $"{{\n  a # note%c{char separator} b\n}}"

[<Theory>]
[<InlineData(0x2028)>]
[<InlineData(0x2029)>]
let ``Parser must keep a Unicode line or paragraph separator of a string`` (separator : int) =
    let text = $"one%c{char separator}two"
    test (queryWithArgumentValue (StringValue text)) $"{{ rate(by: \"%s{text}\") }}"

[<Theory>]
[<InlineData(0x2028, "{ a", " b }")>]
[<InlineData(0x2029, "{ a", " b }")>]
[<InlineData(0x2028, "", "{ a }")>]
[<InlineData(0x2029, "", "{ a }")>]
[<InlineData(0x2028, "{ a }", "")>]
[<InlineData(0x2029, "{ a }", "")>]
[<InlineData(0x2028, "query A { a }", "query B { b }")>]
[<InlineData(0x2029, "query A { a }", "query B { b }")>]
let ``Parser must reject a Unicode line or paragraph separator between tokens`` (separator : int) (before : string) (after : string) =
    Assert.Throws<FormatException> (fun () -> parse $"%s{before}%c{char separator}%s{after}" |> ignore)
    |> ignore

[<Theory>]
[<InlineData "???">]
[<InlineData "}">]
[<InlineData "b">]
[<InlineData "\"text\"">]
let ``Parser must reject text after the last definition`` (text : string) =
    Assert.Throws<FormatException> (fun () -> parse $"{{ a }} %s{text}" |> ignore)
    |> ignore

[<Theory>]
[<InlineData " , \r\n\t">]
[<InlineData " # comment">]
[<InlineData "\n# comment\n">]
let ``Parser must skip ignored tokens after the last definition`` (ignoredTokens : string) =
    let expected = field "a" |> queryWithSelection |> doc1
    test expected $"{{ a }}%s{ignoredTokens}"

[<Fact>]
let ``Input objects with two fields of the same name are syntax errors`` () =
    // Only the last one of the fields would be left of the object, so validation would never see the variable
    let message =
        tryParse "query ($q: String, $v: Item = { name: $q, name: \"x\" }) { f(a: $v) }"
        |> wantError
    Assert.Contains ("There can be only one input field named 'name'.", message, StringComparison.Ordinal)

[<Fact>]
let ``Input objects may use the name of a field again at another level`` () =
    tryParse "{ f(a: { name: { name: 1 }, items: [{ name: 2 }, { name: 3 }] }) }"
    |> wantDocument
    |> ignore

[<Fact>]
let ``Parser must parse query with multiple arguments``() =
    let profilePic =
        [ argInt "width" 100; argInt "height" 50 ]
        |> fieldWithNameAndArgs "profilePic"

    let expected =
        [ field "id"; field "name"; profilePic ]
        |> fieldWithNameAndArgsAndSelections "user" [ argInt "id" 4 ]
        |> queryWithSelection
        |> doc1

    test expected """{
      user(id: 4) {
        id
        name
        profilePic(width: 100, height: 50)
      }
    }"""

[<Fact>]
let ``Parser must parse non-null and list types`` () =
    let variables = [
        var (NonNullType (NamedType "Int")) None "a"
        var (NonNullType (ListType (NonNullType (NamedType "Int")))) None "b"
        var (ListType (NamedType "Int")) None "c"
    ]
    let expected =
        [ field "a" ]
        |> queryWithVariablesAndSelections variables
        |> doc1
    test expected "query ($a: Int!, $b: [Int!]!, $c: [Int]) { a }"

[<Fact>]
let ``Parser must parse query with field alias``() =
    let profilePic alias size =
        [ argInt "size" size ]
        |> fieldWithNameAndArgs "profilePic"
        |> withAlias alias

    let expected =
        [ field "id"; field "name"; profilePic "smallPic" 64; profilePic "bigPic" 1024 ]
        |> fieldWithNameAndArgsAndSelections "user" [ argInt "id" 4 ]
        |> queryWithSelection
        |> doc1

    test expected """{
      user(id: 4) {
        id
        name
        smallPic: profilePic(size: 64)
        bigPic:profilePic(size: 1024)
      }
    }"""

[<Fact>]
let ``Parser must parse query with top level field alias``() =
    let expected =
        [ field "id"; field "name" ]
        |> fieldWithNameAndArgsAndSelections "user" [ argInt "id" 4 ]
        |> withAlias "zuck"
        |> queryWithSelection
        |> doc1
    test expected """{
      zuck: user(id: 4) {
        id
        name
      }
    }"""

[<Fact>]
let ``Parser must parse query without fragments``() =
    let friends name =
        [ field "id"; field "name"; fieldWithNameAndArgs "profilePic" [ argInt "size" 50 ] ]
        |> fieldWithNameAndArgsAndSelections name [ argInt "first" 10 ]

    let expected =
        [ friends "friends"; friends "mutualFriends" ]
        |> fieldWithNameAndArgsAndSelections "user" [ argInt "id" 4 ]
        |> namedQuerWithSelection "noFragments"
        |> doc1

    test expected """query noFragments {
      user(id: 4) {
        friends(first: 10) {
          id
          name
          profilePic(size: 50)
        }
        mutualFriends(first: 10) {
          id
          name
          profilePic(size: 50)
        }
      }
    }"""

[<Fact>]
let ``Parser must parse query with fragments ``() =
    let friends name = spread "friendFields" |> fieldWithNameArgsAndSelection name [ argInt "first" 10 ]

    let withFragments =
        [ friends "friends"; friends "mutualFriends" ]
        |> fieldWithNameAndArgsAndSelections "user" [ argInt "id" 4 ]
        |> namedQuerWithSelection "withFragments"

    let friendFields =
        [ field "id"; field "name"; fieldWithNameAndArgs "profilePic" [ argInt "size" 50 ] ]
        |> fragment "friendFields" "User"

    let expected = docN [ withFragments; friendFields ]
    test expected """query withFragments {
      user(id: 4) {
        friends(first: 10) {
          ...friendFields
        }
        mutualFriends(first: 10) {
          ...friendFields
        }
      }
    }
    fragment friendFields on User {
      id
      name
      profilePic(size: 50)
    }"""

[<Fact>]
let ``Parser must parse query with nested fragments ``() =
    let friends name = spread "friendFields" |> fieldWithNameArgsAndSelection name [ argInt "first" 10 ]

    let withFragments =
        [ friends "friends"; friends "mutualFriends" ]
        |> fieldWithNameAndArgsAndSelections "user" [ argInt "id" 4 ]
        |> namedQuerWithSelection "withNestedFragments"

    let standardProfilePic = fieldWithNameAndArgs "profilePic" [ argInt "size" 50 ] |> fragmentWithCondAndSelection "standardProfilePic" "User"

    let friendFields =
        [ field "id"; field "name"; spread "standardProfilePic" ]
        |> fragment "friendFields" "User"

    let expected = docN [ withFragments; friendFields; standardProfilePic ]
    test expected """query withNestedFragments {
      user(id: 4) {
        friends(first: 10) {
          ...friendFields
        }
        mutualFriends(first: 10) {
          ...friendFields
        }
      }
    }
    fragment friendFields on User {
      id
      name
      ...standardProfilePic
    }
    fragment standardProfilePic on User {
      profilePic(size: 50)
    }"""

[<Fact>]
let ``Parser must parse query with type conditions``() =
    let nestedFrag name typ fieldName =
        field "count"
        |> fieldWithNameAndSelection fieldName
        |> fragmentWithCondAndSelection name typ

    let userFragment = nestedFrag "userFragment" "User" "friends"
    let pageFragment = nestedFrag "pageFragment" "Page" "likers"

    let fragmentTyping =
        [ field "handle"
          spread "userFragment"
          spread "pageFragment" ]
        |> fieldWithNameAndArgsAndSelections "profiles" [ arg "handles" (ListValue [ StringValue "zuck"; StringValue "cocacola" ]) ]
        |> namedQuerWithSelection "FragmentTyping"

    let expected = [ fragmentTyping; userFragment; pageFragment ] |> docN
    test expected """query FragmentTyping {
      profiles(handles: ["zuck", "cocacola"]) {
        handle
        ...userFragment
        ...pageFragment
      }
    }
    fragment userFragment on User {
      friends {
        count
      }
    }
    fragment pageFragment on Page {
      likers {
        count
      }
    }"""

[<Fact>]
let ``Parser must parse query with inline fragments``() =
    let nestedFragment typ fieldName =
        field "count"
        |> fieldWithNameAndSelection fieldName
        |> inlineFragmentWithCondAndSelection typ

    let userFragment = nestedFragment "User" "friends"
    let pageFragment = nestedFragment "Page" "likers"

    let inlineFragmentTyping =
        [ field "handle"; userFragment; pageFragment ]
        |> fieldWithNameAndArgsAndSelections "profiles" [ arg "handles" (ListValue [ StringValue "zuck"; StringValue "cocacola" ]) ]
        |> namedQuerWithSelection "inlineFragmentTyping"

    let expected = inlineFragmentTyping |> doc1
    test expected """query inlineFragmentTyping {
      profiles(handles: ["zuck", "cocacola"]) {
        handle
        ... on User {
          friends {
            count
          }
        }
        ... on Page {
          likers {
            count
          }
        }
      }
    }"""

[<Fact>]
let ``Parser must parse query with fragment directives``() =
    let maybeFragment =
        field "name"
        |> fieldWithNameAndSelection "me"
        |> fragmentWithCondAndSelection "maybeFragment" "Query"

    let b = (refType "Boolean")
    let v = var b None "condition"

    let hasConditionalFragment =
        arg "if" (VariableName "condition")
        |> directive1 "include"
        |> spreadWithDirective "maybeFragment"
        |> namedQueryWithVariableAndSelection "hasConditionalFragment" v

    let expected = docN [ hasConditionalFragment; maybeFragment ]
    test expected """query hasConditionalFragment($condition: Boolean) {
      ...maybeFragment @include(if: $condition)
    }
    fragment maybeFragment on Query {
      me {
        name
      }
    }
    """

[<Literal>]
let KitchenSink = """# Copyright (c) 2015, Facebook, Inc.
# All rights reserved.
#
# This source code is licensed under the BSD-style license found in the
# LICENSE file in the root directory of this source tree. An additional grant
# of patent rights can be found in the PATENTS file in the same directory.

query queryName($foo: ComplexType, $site: Site = MOBILE) {
  whoever123is: node(id: [123, 456]) {
    id ,
    ... on User @defer {
      field2 {
        id ,
        alias: field1(first:10, after:$foo,) @include(if: $foo) {
          id,
          ...frag
        }
      }
    }
    ... @skip(unless: $foo) {
      id
    }
    ... {
      id
    }
  }
}

mutation likeStory {
  like(story: 123) @defer {
    story {
      id
    }
  }
}

subscription StoryLikeSubscription($input: StoryLikeSubscribeInput) {
  storyLikeSubscribe(input: $input) {
    story {
      likers {
        count
      }
      likeSentence {
        text
      }
    }
  }
}

fragment frag on Friend {
  foo(size: $size, bar: $b, obj: {key: "value"})
}

{
  unnamed(truthy: true, falsey: false),
  query
}"""

[<Fact>]
let ``Parser must parse kitchen sink``() =
    parse KitchenSink

[<Fact>]
let ``Parser must parse minified shorthand query followed by fragment without whitespace`` () =
    let expected =
        docN [
            queryWithSelection (field "__typename")
            fragmentWithCondAndSelection "X" "Query" (field "__typename")
        ]
    test expected "{__typename}fragment X on Query{__typename}"

[<Fact>]
let ``Parser must parse minified named query followed by fragment without whitespace`` () =
    let expected =
        docN [
            namedQuerWithSelection "A" (field "__typename")
            fragmentWithCondAndSelection "X" "Query" (field "__typename")
        ]
    test expected "query A{__typename}fragment X on Query{__typename}"

[<Fact>]
let ``Parser must parse minified adjacent named queries without whitespace`` () =
    let expected =
        docN [
            namedQuerWithSelection "A" (field "__typename")
            namedQuerWithSelection "B" (field "__typename")
        ]
    test expected "query A{__typename}query B{__typename}"

[<Fact>]
let ``Parser must parse minified named query followed by multiple fragments without whitespace`` () =
    // Shape used by graphql-js getIntrospectionQuery() and JS tooling (minified).
    let query =
        "query IntrospectionQuery{__schema{queryType{name}}}fragment FullType on __Type{kind name}fragment InputValue on __InputValue{name}"
    let doc = parse query
    equals 3 doc.Definitions.Length

/// Checks that a string literal in a document has the value
let private testString (expected : string) (literal : string) =
    let expectedDocument =
        fieldWithNameAndArgs "f" [ argString "v" expected ]
        |> queryWithSelection
        |> doc1
    test expectedDocument $"{{ f(v: %s{literal}) }}"

[<Theory>]
[<InlineData("\"\"\"abc\"\"\"", "abc")>]
[<InlineData("\"\"\"\"\"\"", "")>]
[<InlineData("\"\"\"\n    a\n      b\n  \"\"\"", "a\n  b")>]
[<InlineData("\"\"\"\n    Hello,\n      World!\n\n    Yours,\n      GraphQL.\n  \"\"\"", "Hello,\n  World!\n\nYours,\n  GraphQL.")>]
let ``Parser must parse a block string`` (literal : string, expected : string) = testString expected literal

[<Theory>]
// The blank lines at the beginning and at the end are removed, however many there are
[<InlineData("\"\"\" \n\t\n\n  a\n \n\"\"\"", "a")>]
[<InlineData("\"\"\"  \n \t \n\"\"\"", "")>]
// The indentation of the first line stays and does not count for the others
[<InlineData("\"\"\"  a\n    b\n   c\"\"\"", "  a\n b\nc")>]
[<InlineData("\"\"\"a\n    b\"\"\"", "a\nb")>]
// A blank line between others does not count either and loses no more than the common indentation
[<InlineData("\"\"\"\n  a\n\n \n    \n  b\n\"\"\"", "a\n\n\n  \nb")>]
// A tab is one character of an indentation
[<InlineData("\"\"\"\n\ta\n\t  b\n\"\"\"", "a\n  b")>]
// The white space at the end of a line stays
[<InlineData("\"\"\"\n  a  \n  b\n\"\"\"", "a  \nb")>]
// Every line terminator becomes a line feed
[<InlineData("\"\"\"a\r\nb\rc\nd\"\"\"", "a\nb\nc\nd")>]
let ``Parser must remove the common indentation and the blank lines around the text of a block string`` (literal : string, expected : string) =
    testString expected literal

[<Theory>]
[<InlineData("\"\"\"a \"b\" \"\"c\"\"\"", "a \"b\" \"\"c")>]
[<InlineData("\"\"\"\\\"\"\"\"\"\"", "\"\"\"")>]
[<InlineData("\"\"\"a\\\"\"\"b\\\"\"\"\"\"\"", "a\"\"\"b\"\"\"")>]
// The second backslash escapes the quotes, and the first one is text
[<InlineData("\"\"\"a\\\\\"\"\"b\"\"\"", "a\\\"\"\"b")>]
[<InlineData("\"\"\"\\n \\u{1F600} \\u0041 \\ \\\"a\"\"\"", "\\n \\u{1F600} \\u0041 \\ \\\"a")>]
[<InlineData("\"\"\"# {[(,\"\"\"", "# {[(,")>]
let ``Parser must take everything but three escaped quotes in a block string as it is`` (literal : string, expected : string) =
    testString expected literal

[<Theory>]
[<InlineData(0x2028)>]
[<InlineData(0x2029)>]
let ``Parser must not end a line of a block string at a Unicode separator`` (separator : int) =
    let text = $"a%c{char separator}  b"
    testString text $"\"\"\"%s{text}\"\"\""

[<Theory>]
[<InlineData("\"\\u{1F600}\"", "\U0001F600")>]
[<InlineData("\"a\\u{1f600}b\"", "a\U0001F600b")>]
[<InlineData("\"\\u{41}\"", "A")>]
[<InlineData("\"\\u{0}\"", "\000")>]
[<InlineData("\"\\u{0000000000000000000041}\"", "A")>]
[<InlineData("\"\\u{D7FF}\\u{E000}\"", "\uD7FF\uE000")>]
[<InlineData("\"\\u{10FFFF}\"", "\U0010FFFF")>]
[<InlineData("\"\\uD83D\\uDE00\"", "\U0001F600")>]
[<InlineData("\"\\u0041\\u00e9\\u{42}\"", "A\u00E9B")>]
let ``Parser must parse Unicode escapes`` (literal : string, expected : string) = testString expected literal

[<Theory>]
[<InlineData "\"\\u{D83D}\"">]
[<InlineData "\"\\u{D83D}\\u{DE00}\"">]
[<InlineData "\"\\u{DFFF}\"">]
[<InlineData "\"\\uDE00\"">]
[<InlineData "\"\\u{110000}\"">]
[<InlineData "\"\\u{FFFFFFFF}\"">]
[<InlineData "\"\\u{FFFFFFFFFFFFFFFFFFFF}\"">]
let ``Parser must reject an escape of a code point that is not a Unicode character`` (literal : string) =
    match tryParse $"{{ f(v: %s{literal}) }}" with
    | Ok document -> fail $"Expected a syntax error, but got %A{document}"
    | Error message -> Assert.Contains ("The escape sequence does not describe a Unicode character.", message, StringComparison.Ordinal)

[<Theory>]
[<InlineData "\"\\uD83D\"">]
[<InlineData "\"\\uD83Dabc\"">]
[<InlineData "\"\\uD83D\\u0041\"">]
[<InlineData "\"\\uD83D\\uD83D\"">]
[<InlineData "\"\\uD83D\\u{DE00}\"">]
[<InlineData "\"\\u{}\"">]
[<InlineData "\"\\u{1F600\"">]
[<InlineData "\"\\u{1G}\"">]
[<InlineData "\"\\u12\"">]
[<InlineData "\"\\x\"">]
[<InlineData "\"\"\"abc">]
[<InlineData "\"\"\"abc\"\"">]
[<InlineData "\"\"\"abc\\\"\"\"">]
[<InlineData "\"\"\"abc\"\"\"\"">]
[<InlineData "\"\"\"\"">]
let ``Parser must reject a malformed string`` (literal : string) =
    match tryParse $"{{ f(v: %s{literal}) }}" with
    | Ok document -> fail $"Expected a syntax error, but got %A{document}"
    | Error message -> Assert.StartsWith ("Error in Ln: 1 Col: ", message, StringComparison.Ordinal)
