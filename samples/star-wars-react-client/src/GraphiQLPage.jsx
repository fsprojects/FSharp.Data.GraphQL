import { createTransport } from '@graphiql/toolkit'
import { GraphiQL } from 'graphiql'
import 'graphiql/setup-workers/vite'
import 'graphiql/style.css'
import { parse } from 'graphql'
import { hasSeveralResults, httpUrl, socket } from './graphql.js'
import { sampleOperations } from './sampleOperations.js'

const http = createTransport({ url: httpUrl, supportedMethods: ['POST'], enableIncrementalDelivery: false })

/** Hands the results over as they come, each with the measurements that GraphiQL shows. */
function sendOverSocket({ query, operationName, variables }) {
  const started = performance.now()
  const results = socket.iterate({ query, operationName, variables })
  return {
    async next() {
      const { done, value: body } = await results.next()
      if (done) return { done, value: undefined }
      return {
        done,
        value: {
          ok: !body.errors,
          body,
          timing: { totalMs: performance.now() - started },
          size: { response: new TextEncoder().encode(JSON.stringify(body)).length },
        },
      }
    },
    return: () => results.return(),
    [Symbol.asyncIterator]() {
      return this
    },
  }
}

/** A query with a syntax error goes over HTTP too, so that the page shows what the API says about it. */
function needsSocket(query, operationName) {
  try {
    return hasSeveralResults(parse(query), operationName)
  } catch {
    return false
  }
}

const transport = {
  ...http,
  send: (request) => (needsSocket(request.query, request.operationName) ? sendOverSocket(request) : http.send(request)),
}

export default function GraphiQLPage() {
  return <GraphiQL transport={transport} defaultTabs={sampleOperations} />
}
