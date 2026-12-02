/// <reference types="vitest/config" />
import { execSync } from 'node:child_process'
import react from '@vitejs/plugin-react'
import { defineConfig } from 'vite'

// "Last updated" on the Help pages: FLAME_UPDATED if given (an ISO date, e.g. from CI), else the date of the
// latest Git commit, else the build time (Docker builds have no .git folder, so there it is the image build).
function lastUpdated(): string {
  if (process.env.FLAME_UPDATED) return process.env.FLAME_UPDATED
  try {
    const d = execSync('git log -1 --format=%cI', { stdio: ['ignore', 'pipe', 'ignore'] }).toString().trim()
    if (d) return d
  } catch { /* not a Git checkout */ }
  return new Date().toISOString()
}

// Dev: the plumber API runs on :8000 and is proxied under /api.
// Prod: plumber serves web/dist and the API from one origin, so no CORS is needed.
// FLAME_BASE_PATH (e.g. "/flame/") is for serving the app under a subpath behind
// a reverse proxy that strips the prefix before forwarding to the container; it
// must be set at build time (`FLAME_BASE_PATH=/flame/ npm run build`), since it's
// baked into the built asset paths and the router's basename.
export default defineConfig({
  base: process.env.FLAME_BASE_PATH || '/',
  plugins: [react()],
  define: { __FLAME_UPDATED__: JSON.stringify(lastUpdated()) },
  server: {
    port: 5173,
    strictPort: true,
    proxy: {
      '/api': { target: 'http://127.0.0.1:8000', changeOrigin: false },
    },
  },
  build: {
    outDir: 'dist',
    sourcemap: false,
    chunkSizeWarningLimit: 4000, // plotly.js is large by design
  },
  test: {
    environment: 'node',
    include: ['src/**/*.test.ts'],
  },
})
