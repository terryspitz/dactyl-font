// Zero-dependency Markdown-to-HTML renderer for GitHub Pages docs.
// Calls GitHub's POST /markdown API with GITHUB_TOKEN when available to avoid
// the shared unauthenticated runner IP rate limit (60 req/hr).
//
// Usage:
//   node web/scripts/renderDocs.mjs --out <outDir> <file1.md> [file2.md ...]
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs'
import path from 'node:path'
import process from 'node:process'
import { fileURLToPath } from 'node:url'

export function extractTitle(markdown, fallback) {
  const match = markdown.match(/^#\s+(.+)$/m)
  return match ? match[1].trim() : fallback
}

export function escapeHtml(str) {
  return String(str)
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
    .replaceAll("'", '&#39;')
}

export function wrapHtml({ title, content }) {
  return `<!DOCTYPE html>
<html>
<head>
<meta charset="utf-8" />
<meta name="viewport" content="width=device-width, initial-scale=1" />
<title>${escapeHtml(title)}</title>
<link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/github-markdown-css@5/github-markdown-light.min.css" />
<style>
.markdown-body {
  box-sizing: border-box;
  min-width: 200px;
  max-width: 980px;
  margin: 0 auto;
  padding: 45px;
  font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Helvetica, Arial, sans-serif;
}

@media (max-width: 767px) {
  .markdown-body {
    padding: 15px;
  }
}
</style>
</head>
<body>
<article class="markdown-body">
${content}
</article>
</body>
</html>
`
}

export async function renderMarkdown(
  markdown,
  { token = '', apiUrl = 'https://api.github.com' } = {},
) {
  const endpoint = `${apiUrl.replace(/\/$/, '')}/markdown`
  const headers = {
    Accept: 'application/vnd.github+json',
    'Content-Type': 'application/json',
    'X-GitHub-Api-Version': '2022-11-28',
    'User-Agent': 'dactyl-font-deploy-pages',
  }
  if (token) {
    headers.Authorization = `Bearer ${token}`
  }

  const res = await globalThis.fetch(endpoint, {
    method: 'POST',
    headers,
    body: JSON.stringify({ text: markdown, mode: 'gfm' }),
  })

  if (!res.ok) {
    const remaining = res.headers.get('x-ratelimit-remaining')
    const limit = res.headers.get('x-ratelimit-limit')
    const rateInfo =
      remaining !== null || limit !== null
        ? ` (ratelimit ${remaining ?? '?'}/${limit ?? '?'})`
        : ''
    let body = await res.text()
    if (token && body.includes(token)) {
      body = body.replaceAll(token, '[REDACTED]')
    }
    throw new Error(
      `GitHub Markdown API failed with HTTP ${res.status}${rateInfo}: ${body}`,
    )
  }

  return res.text()
}

export async function renderDocs({
  files,
  outDir,
  token = '',
  apiUrl = 'https://api.github.com',
}) {
  if (!token) {
    console.warn(
      'Warning: GITHUB_TOKEN is not set; requests to the GitHub Markdown API will be unauthenticated and subject to low rate limits.',
    )
  }

  for (const relPath of files) {
    const markdown = readFileSync(relPath, 'utf8')
    const fallback = path.basename(relPath, path.extname(relPath))
    const title = extractTitle(markdown, fallback)
    const content = await renderMarkdown(markdown, { token, apiUrl })
    const outPath = path.join(outDir, relPath.replace(/\.md$/i, '.html'))
    mkdirSync(path.dirname(outPath), { recursive: true })
    writeFileSync(outPath, wrapHtml({ title, content }), 'utf8')
    console.log(`rendered ${relPath} -> ${outPath}`)
  }
}

function parseArgs(argv) {
  let outDir = ''
  const files = []
  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i]
    if (arg === '--out') {
      if (i + 1 >= argv.length) {
        throw new Error('Missing value for --out')
      }
      outDir = argv[i + 1]
      i += 1
    } else if (arg.startsWith('--out=')) {
      outDir = arg.slice('--out='.length)
    } else {
      files.push(arg)
    }
  }
  if (!outDir || files.length === 0) {
    throw new Error(
      'Usage: node web/scripts/renderDocs.mjs --out <outDir> <file1.md> [file2.md ...]',
    )
  }
  return { outDir, files }
}

async function main() {
  const { outDir, files } = parseArgs(process.argv.slice(2))
  await renderDocs({
    files,
    outDir,
    token: process.env.GITHUB_TOKEN || '',
    apiUrl: process.env.GITHUB_API_URL || 'https://api.github.com',
  })
}

const isDirectRun =
  process.argv[1] &&
  fileURLToPath(import.meta.url) === path.resolve(process.argv[1])

if (isDirectRun) {
  main().catch((err) => {
    console.error(err instanceof Error ? err.message : String(err))
    process.exit(1)
  })
}
