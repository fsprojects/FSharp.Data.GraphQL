// The MIT License (MIT)
/// Copyright (c) 2015-Mar 2016 Kevin Thompson @kthompson
// Copyright (c) 2016 Bazinga Technologies Inc

module FSharp.Data.GraphQL.Tests.ParserTests

open System
open Xunit
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Parser

let test ast query =
    let result = parse query
    equals ast result

let docN definitions = { Document.Definitions = definitions }
let doc1 definition = docN [ definition ]

let namedQueryWithVariablesAndSelections name variables selections =
    OperationDefinition { OperationType = Query
                          Name = ValueSome name
                          Directives = []
                          VariableDefinitions = variables
                          SelectionSet = selections }

let namedQueryWithVariableAndSelection name variable selection = namedQueryWithVariablesAndSelections name [ variable ] [ selection ]
let namedQueryWithSelections name = namedQueryWithVariablesAndSelections name []
let namedQuerWithSelection name selection = namedQueryWithSelections name [ selection ]
let queryWithSelections selections =
    OperationDefinition { OperationType = Query
                          Name = ValueNone
                          Directives = []
                          VariableDefinitions = []
                          SelectionSet = selections }
let queryWithSelection selection = queryWithSelections [ selection ]

let arg name value = { Argument.Name = name; Value = value }
let argInt name value = arg name (IntValue (int64 value))
let argString name value = arg name (StringValue value)
let argNull name = arg name NullValue
let fieldWithNameAndArgsAndSelections name arguments selections =
    Field { Name = name
            Alias = ValueNone
            Directives = []
            Arguments = arguments
            SelectionSet = selections }

let fieldWithNameArgsAndSelection name arguments selection = fieldWithNameAndArgsAndSelections name arguments [ selection ]
let fieldWithNameAndArgs name arguments = fieldWithNameAndArgsAndSelections name arguments []
let fieldWithNameAndSelections name = fieldWithNameAndArgsAndSelections name []
let fieldWithNameAndSelection name selection = fieldWithNameAndSelections name [ selection ]
let field name = fieldWithNameAndSelections name []

let withAlias alias x =
    match x with
    | Field f -> Field { f with Alias = ValueSome alias }
    | _ -> x

let fragment name typeCondition selections =
    FragmentDefinition { Name = ValueSome name
                         TypeCondition = ValueSome typeCondition
                         Directives = []
                         SelectionSet = selections }

let fragmentWithCondAndSelection name typeCondition selection = fragment name typeCondition [ selection ]

let inlieFragment typeCondition selections =
    InlineFragment { Name = ValueNone
                     TypeCondition = ValueSome typeCondition
                     Directives = []
                     SelectionSet = selections }

let inlineFragmentWithCondAndSelection typeCondition selection = inlieFragment typeCondition [ selection ]

let spreadWithDirectives name directives = FragmentSpread { Name = name; Directives = directives }

let spreadWithDirective name directive = spreadWithDirectives name [ directive ]
let spread name = spreadWithDirectives name []
let varType list nullable name = NamedType name
let valueType = varType false false
let refType = varType false true
let listType = varType true false

let var vtype defaultValue name = { VariableName = name; Type = vtype; DefaultValue = defaultValue }
let directive name arguments = { Directive.Name = name; Arguments = arguments }
let directive1 name argument = directive name [ argument ]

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
let ``Parser must parse integers`` (literal : string) (expected : int) =
    test (queryWithArgumentValue (IntValue (int64 expected))) $"{{ rate(by: %s{literal}) }}"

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
    |]

[<Theory>]
[<MemberData(nameof floats)>]
let ``Parser must parse floats`` (literal : string) (expected : float) =
    test (queryWithArgumentValue (FloatValue expected)) $"{{ rate(by: %s{literal}) }}"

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
