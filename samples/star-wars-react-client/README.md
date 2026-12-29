# Star Wars web client

A React client of the [Star Wars API](../star-wars-api), built with Vite. It has two pages:

- **Star Wars** loads a hero and their friends through Apollo Client. The friends come one by one (`@stream`), after the hero (`@defer`) or together with the hero. A check box changes a planet through a mutation, and a subscription brings the change to every open window.
- **GraphiQL** is an IDE for the API with ready-made operations in its tabs.

## Start

The client needs [Node.js](https://nodejs.org) 22.13 or a later release of 22, 24, or 26 or later.

Start the API with the launch profile `http` or `https`: press F5 in Visual Studio, or run the following command and open <http://localhost:8086/index.html>.

```powershell
dotnet run --project samples/star-wars-api
```

The API starts the development server of the client through `Microsoft.AspNetCore.SpaProxy` and redirects the browser to it. The first start takes longer, because it installs the npm packages.

To work on the client alone, start the API with the launch profile `API only`, run `npm run dev` in this folder and open <http://localhost:8090/index.html>.

| Command | What it does |
| --- | --- |
| `npm run dev` | Installs the packages when they have changed and starts the development server |
| `npm run build` | Installs the packages when they have changed and builds the client into `dist` |
| `npm run lint` | Checks the code with ESLint |

## Requests to the API

| Operation | Transport |
| --- | --- |
| Query, mutation | HTTP, `POST /` |
| Subscription, `@defer`, `@stream`, `@live` | WebSocket, `/ws` |

The API delivers several results of one operation only over WebSocket. Over HTTP it answers a query with `@defer` or `@stream` with the first part of the result and nothing more. [`src/graphql.js`](src/graphql.js) chooses the transport.

The development server passes the requests on to the first `http` address in the environment variable `ASPNETCORE_URLS`, which the API hands over, or to `http://localhost:8086` when there is none.

## Publish

`dotnet publish samples/star-wars-api` builds the client and puts it into the folder `wwwroot` of the published API, which serves it at `/index.html`.
