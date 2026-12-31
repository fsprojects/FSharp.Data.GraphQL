import { lazy, Suspense, useSyncExternalStore } from 'react'
import StarWarsPage from './StarWarsPage.jsx'

// GraphiQL brings a whole code editor, so it is loaded only when its page is opened
const GraphiQLPage = lazy(() => import('./GraphiQLPage.jsx'))

function subscribeToHash(onChange) {
  window.addEventListener('hashchange', onChange)
  return () => window.removeEventListener('hashchange', onChange)
}

export default function App() {
  const isGraphiQL = useSyncExternalStore(subscribeToHash, () => window.location.hash === '#graphiql')

  return (
    <>
      <nav>
        <a href="#star-wars" aria-current={isGraphiQL ? undefined : 'page'}>Star Wars</a>
        <a href="#graphiql" aria-current={isGraphiQL ? 'page' : undefined}>GraphiQL</a>
      </nav>
      <main>
        <Suspense fallback={<p className="page">Loading GraphiQL…</p>}>
          {isGraphiQL ? <GraphiQLPage /> : <StarWarsPage />}
        </Suspense>
      </main>
    </>
  )
}
