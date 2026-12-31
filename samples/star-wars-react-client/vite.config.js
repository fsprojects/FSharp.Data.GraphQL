import { env } from 'node:process'
import react from '@vitejs/plugin-react'
import { defineConfig } from 'vite'

// star-wars-api starts this server and passes its own addresses in ASPNETCORE_URLS.
// When `npm run dev` is started by hand, the API is expected at the address from its launch profiles.
const api = env.ASPNETCORE_URLS?.split(';').find((url) => url.startsWith('http:')) ?? 'http://localhost:8086'

export default defineConfig({
  plugins: [react()],
  server: {
    // star-wars-api expects the client at exactly this port, see SpaProxyServerUrl in star-wars-api.fsproj
    port: 8090,
    strictPort: true,
    proxy: {
      // The API answers GraphQL requests at "/", where the browser gets the page itself, so only POST goes to the API
      '^/$': { target: api, bypass: ({ method, url }) => (method === 'POST' ? undefined : url) },
      '/ws': { target: api, ws: true },
    },
  },
  optimizeDeps: {
    // Vite finds the web workers of the GraphiQL editor only in modules that it does not bundle beforehand
    exclude: ['graphiql/setup-workers/vite', '@graphiql/react/setup-workers/vite'],
  },
  build: {
    // GraphiQL brings a large code editor and files with directives for a compiler that is not used here.
    // Both are fine, and without these settings the build prints a warning for each of them.
    chunkSizeWarningLimit: 2500,
    rolldownOptions: { checks: { moduleLevelDirective: false } },
  },
})
