// Compares the module in dist/ with `curly-tools to-hs --pretty` on every
// .curly file of the repository, and translates the examples of the page.
//
//   node curly-web/test/compare.mjs PATH-OF-CURLY-TOOLS
import { execFile, execFileSync } from "node:child_process"
import { existsSync, readFileSync } from "node:fs"
import { availableParallelism } from "node:os"
import { dirname, join } from "node:path"
import { fileURLToPath } from "node:url"
import { WASI } from "node:wasi"
import jsffi from "../dist/jsffi.js"

const web = dirname(dirname(fileURLToPath(import.meta.url)))
const root = dirname(web)
const tool = process.argv[2]
if (!tool) throw new Error("usage: compare.mjs PATH-OF-CURLY-TOOLS")

const wasi = new WASI({ version: "preview1", args: ["curly"] })
const exports = {}
const { instance } = await WebAssembly.instantiate(readFileSync(join(web, "dist/curly.wasm")), {
  wasi_snapshot_preview1: wasi.wasiImport,
  ghc_wasm_jsffi: jsffi(exports),
})
Object.assign(exports, instance.exports)
wasi.initialize(instance)

/** The project's setting, from the nearest curly.toml. */
function overloadedStrings(file) {
  for (let dir = dirname(file); dir.startsWith(root); dir = dirname(dir)) {
    const config = join(dir, "curly.toml")
    if (existsSync(config)) return /^\s*overloaded-strings\s*=\s*true/m.test(readFileSync(config, "utf8"))
  }
  return false
}

/** Are the pieces to colour not empty, in order and inside the text? */
function inOrder(tokens, text) {
  let end = 0
  for (let i = 0; i < tokens.length; i += 3) {
    if (tokens[i] < end || tokens[i + 1] <= tokens[i]) return false
    end = tokens[i + 1]
  }
  return end <= [...text].length
}

const native = file => new Promise(resolve =>
  execFile(tool, ["to-hs", "--pretty", file], { timeout: 60_000, maxBuffer: 1 << 26 }, (error, stdout) => {
    if (error && typeof error.code !== "number") throw error
    resolve(error ? null : stdout)
  }))

const failures = []
const files = execFileSync("git", ["ls-files", "-z", "*.curly"], { cwd: root, encoding: "utf8" }).split("\0").filter(Boolean)
const queue = files.map(f => join(root, f))
await Promise.all(Array.from({ length: availableParallelism() }, async () => {
  for (let file; (file = queue.pop());) {
    const expected = await native(file)
    const source = readFileSync(file, "utf8")
    const result = JSON.parse(exports.translate(source, overloadedStrings(file)))
    // The lint can stop the page where to-hs, which does not run it, goes on.
    const lintOnly = result.haskell === null && result.diagnostics.filter(d => d.severity === "error").every(d => d.rule.startsWith("lint/"))
    if (result.haskell !== expected && !lintOnly) failures.push(`${file}: differs from curly-tools`)
    if (!inOrder(result.tokens, source) || !inOrder(result.haskellTokens, result.haskell ?? "")) failures.push(`${file}: highlights overlap or leave the text`)
  }
}))

const page = readFileSync(join(web, "index.html"), "utf8")
const examples = [...page.matchAll(/<script type="text\/curly"[^>]* data-name="([^"]*)">([^]*?)<\/script>/g)]
// The page finds the functions to fold by the heading above them.
const helperHeading = JSON.parse(page.match(/const helperHeading = (".*")/)[1])
let folded = 0
for (const [tag, name, source] of examples) {
  const result = JSON.parse(exports.translate(source.trimStart(), tag.slice(0, tag.indexOf(">")).includes('data-overloaded="true"')))
  if (result.haskell === null || result.diagnostics.length > 0) failures.push(`example ${name}: ${JSON.stringify(result.diagnostics)}`)
  if (result.haskell?.includes(helperHeading)) folded++
}
if (folded === 0) failures.push("no example has the heading of the helper functions")

if (files.length === 0 || examples.length === 0) failures.push("nothing to compare")
console.log(`${files.length} files, ${examples.length} examples, ${failures.length} failures`)
for (const f of failures) console.log(f)
process.exitCode = failures.length ? 1 : 0
