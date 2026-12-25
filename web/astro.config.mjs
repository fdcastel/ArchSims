import { defineConfig } from 'astro/config';
import svelte from '@astrojs/svelte';

// Static output — the build drops straight onto any static host.
// The @astrojs/cloudflare adapter is reserved for future SSR work; static builds
// need no adapter at all (see Phase 6).
// Absolute site URL, needed for canonical links and Open Graph images (social
// scrapers ignore relative image paths).
//
// Deliberately NOT hardcoded to any production domain: this repo is the
// open-source version, and a fork that deployed with someone else's host baked
// in would advertise that site in its share cards. Every deployment exports its
// own SITE_URL at build time; unset, forks get the harmless placeholder below.
const site = process.env.SITE_URL ?? 'https://archsims.example';

export default defineConfig({
  site,
  output: 'static',
  integrations: [svelte()],
  // The comments of the default theme are too dark (contrast 3.04).
  markdown: { shikiConfig: { theme: 'github-dark-default' } },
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
