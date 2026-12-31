import { separateOperations, visit } from 'graphql'
import { createClient } from 'graphql-ws'

// The addresses of the API. In development Vite passes the requests on to it, see vite.config.js
export const httpUrl = '/'
export const socket = createClient({ url: '/ws' })

const directivesWithSeveralResults = ['defer', 'stream', 'live']

/** The API gives exactly one answer to an HTTP request, so an operation with several results has to go over the WebSocket. */
export function hasSeveralResults(document, operationName) {
  // Only the operation that runs counts, together with the fragments it uses, and not its neighbors in the document
  const selected = separateOperations(document)[operationName ?? ''] ?? document
  let found = false
  visit(selected, {
    OperationDefinition({ operation }) {
      found ||= operation === 'subscription'
    },
    Directive({ name }) {
      found ||= directivesWithSeveralResults.includes(name.value)
    },
  })
  return found
}
