import { defineConfig } from 'astro/config';
import svelte from '@astrojs/svelte';

// Static output for Cloudflare Pages.
// The @astrojs/cloudflare adapter is reserved for future SSR work; static builds
// drop straight into Pages without an adapter (see Phase 6).
// Absolute site URL, needed for canonical links and Open Graph images (social
// scrapers ignore relative image paths).
//
// Deliberately NOT hardcoded to the production domain: this repo is the
// open-source version, and a fork that deployed with dalcastel.com baked in
// would advertise someone else's site in its share cards. Deployments set
// SITE_URL — for the canonical production site that is
// https://archsims.dalcastel.com — and forks get a harmless default.
const site = process.env.SITE_URL ?? 'https://archsims.pages.dev';

export default defineConfig({
  site,
  output: 'static',
  integrations: [svelte()],
  vite: {
    resolve: {
      alias: {
        '@/core': '/src/core',
        '@/ui': '/src/ui',
        '@/assemblers': '/src/assemblers',
        '@/stores': '/src/stores',
        '@/samples': '/src/samples',
      },
    },
  },
});
