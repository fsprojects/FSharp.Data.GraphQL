/** The tabs that GraphiQL shows when it is opened for the first time. */
export const sampleOperations = [
  `# An ordinary query, which gets its answer over HTTP.
query Hero {
  hero(id: "1000") {
    id
    name
    appearsIn
    homePlanet
    friends(first: 2) {
      totalCount
      edges {
        node {
          ... on Human {
            name
          }
          ... on Droid {
            name
            primaryFunction
          }
        }
      }
    }
  }
}
`,
  `# The hero comes at once and the friends later: the API needs half a second for each of them.
query Defer {
  hero(id: "1000") {
    id
    name
    ... @defer {
      friendsStream {
        ... on Human {
          name
        }
        ... on Droid {
          name
        }
      }
    }
  }
}
`,
  `# The friends come one by one, each as soon as the API has it.
query Stream {
  hero(id: "1000") {
    id
    name
    friendsStream @stream {
      ... on Human {
        name
      }
      ... on Droid {
        name
      }
    }
  }
}
`,
  `# The API refuses this query as too complex: the field "friends" of a droid weighs 0.5,
# and all fields of a query together may weigh 2.0 at most.
query Threshold {
  droid(id: "2001") {
    friends {
      ... on Droid {
        friends {
          ... on Droid {
            friends {
              ... on Droid {
                friends {
                  ... on Droid {
                    friends {
                      ... on Droid {
                        name
                      }
                    }
                  }
                }
              }
            }
          }
        }
      }
    }
  }
}
`,
  `# Run this subscription, then change the planet on the Star Wars page in another browser window.
subscription WatchMoon {
  watchMoon(id: "3") {
    id
    name
    isMoon
  }
}
`,
  `mutation SetMoon {
  setMoon(id: "3", isMoon: true) {
    id
    name
    isMoon
  }
}
`,
].map((query) => ({ query }))
