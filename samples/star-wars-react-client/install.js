// `npm run dev` and `npm run build` run this script first, so a fresh clone starts without a separate `npm install`.
// It calls `npm install` only when there is something to install, because even an idle run takes several seconds.
import { execSync } from 'node:child_process'
import { statSync } from 'node:fs'

const modified = (path) => statSync(path, { throwIfNoEntry: false })?.mtimeMs ?? 0

// npm writes this file at the end of every installation
const installed = modified('node_modules/.package-lock.json')

if (installed < Math.max(modified('package.json'), modified('package-lock.json'))) {
  execSync('npm install', { stdio: 'inherit' })
}
