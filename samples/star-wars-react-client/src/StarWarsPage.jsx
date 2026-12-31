import { ApolloClient, ApolloLink, gql, HttpLink, InMemoryCache } from '@apollo/client'
import { GraphQL17Alpha9Handler } from '@apollo/client/incremental'
import { GraphQLWsLink } from '@apollo/client/link/subscriptions'
import { ApolloProvider, useMutation, useQuery, useSubscription } from '@apollo/client/react'
import { useState } from 'react'
import { hasSeveralResults, httpUrl, socket } from './graphql.js'

const client = new ApolloClient({
  link: ApolloLink.split(
    ({ query }) => hasSeveralResults(query),
    new GraphQLWsLink(socket),
    new HttpLink({ uri: httpUrl }),
  ),
  // Apollo Client has to know the members of a union to apply the fragments `... on Human` and `... on Droid`
  cache: new InMemoryCache({ possibleTypes: { Character: ['Human', 'Droid'] } }),
  // The API delivers the results of @defer and @stream in the format of GraphQL.js 17
  incrementalHandler: new GraphQL17Alpha9Handler(),
})

const HUMANS = gql`
  query Humans {
    characters {
      ... on Human {
        id
        name
      }
    }
  }
`

const HERO = gql`
  query Hero($id: String!, $defer: Boolean!, $stream: Boolean!) {
    hero(id: $id) {
      id
      name
      homePlanet
      ... @defer(if: $defer) {
        friendsStream @stream(if: $stream) {
          ... on Human {
            id
            name
          }
          ... on Droid {
            id
            name
          }
        }
      }
    }
  }
`

const PLANET = gql`
  query Planet($id: String!) {
    planet(id: $id) {
      id
      name
      isMoon
    }
  }
`

const SET_MOON = gql`
  mutation SetMoon($id: String!, $isMoon: Boolean!) {
    setMoon(id: $id, isMoon: $isMoon) {
      id
      isMoon
    }
  }
`

const WATCH_MOON = gql`
  subscription WatchMoon($id: String!) {
    watchMoon(id: $id) {
      id
      isMoon
    }
  }
`

const deliveries = [
  { title: 'one by one, @stream', directives: { defer: false, stream: true } },
  { title: 'after the hero, @defer', directives: { defer: true, stream: false } },
  { title: 'together with the hero', directives: { defer: false, stream: false } },
]

function Hero({ id, directives }) {
  const { data, error, loading } = useQuery(HERO, {
    variables: { id, ...directives },
    // Friends from the cache would come all at once, whatever the directives are
    fetchPolicy: 'no-cache',
  })
  if (error) return <p role="alert">{error.message}</p>

  const hero = data?.hero
  return (
    <>
      {hero && <h3>{hero.name}</h3>}
      {hero && <p>Home planet: {hero.homePlanet ?? 'unknown'}</p>}
      <ul>
        {hero?.friendsStream?.map(({ id, name }) => <li key={id}>{name}</li>)}
      </ul>
      {loading && <p>Loading…</p>}
    </>
  )
}

function Heroes() {
  const [id, setId] = useState('1000')
  const [delivery, setDelivery] = useState(deliveries[0])
  const { data, error } = useQuery(HUMANS)
  if (error) return <p role="alert">{error.message}</p>

  // The droids come too, but without the fields that the query asks only of humans
  const humans = data?.characters.filter(({ __typename }) => __typename === 'Human')
  return (
    <section>
      <h2>A hero and their friends</h2>
      <p>The API needs half a second for every friend. Choose how the friends are delivered.</p>
      <select aria-label="Hero" value={id} onChange={({ target }) => setId(target.value)}>
        {humans?.map(({ id, name }) => <option key={id} value={id}>{name}</option>)}
      </select>
      {deliveries.map((option) => (
        <label key={option.title}>
          <input type="radio" name="delivery" checked={option === delivery} onChange={() => setDelivery(option)} />
          {option.title}
        </label>
      ))}
      <Hero id={id} directives={delivery.directives} />
    </section>
  )
}

const deathStar = { id: '3' }

function Moon() {
  // The planet may have changed while the page was closed, and the subscription tells only what happens from now on
  const planet = useQuery(PLANET, { variables: deathStar, fetchPolicy: 'cache-and-network' })
  // The page shows the error below. Without a handler the browser would report it as an unhandled one too.
  const [setMoon, mutation] = useMutation(SET_MOON, { onError() {} })
  // Apollo Client puts every update into its cache, so the check box follows the changes made in other windows
  const subscription = useSubscription(WATCH_MOON, { variables: deathStar })

  const error = planet.error ?? mutation.error ?? subscription.error
  const { name, isMoon } = planet.data?.planet ?? {}
  const update = subscription.data?.watchMoon
  return (
    <section>
      <h2>That's no moon</h2>
      <p>Open this page in two windows: a change made in one of them comes to the other through a subscription.</p>
      <label>
        <input
          type="checkbox"
          checked={isMoon ?? false}
          onChange={({ target }) => setMoon({ variables: { ...deathStar, isMoon: target.checked } })}
        />
        {name} is a moon
      </label>
      <p>The last update from the subscription: {update ? JSON.stringify(update.isMoon) : 'none yet'}</p>
      {error && <p role="alert">{error.message}</p>}
    </section>
  )
}

export default function StarWarsPage() {
  return (
    <ApolloProvider client={client}>
      <div className="page">
        <Heroes />
        <Moon />
      </div>
    </ApolloProvider>
  )
}
