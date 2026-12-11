import { defineConfig } from 'astro/config';
import starlight from '@astrojs/starlight';

export default defineConfig({
  site: 'https://rustlluk.github.io',
  base: '/scRNA-Studio',
  integrations: [
    starlight({
      title: 'scRNA Studio',
      description:
        'Local, privacy-preserving single-cell & plate-based RNA-seq workspace powered by Seurat, editable ggplot2, and optional offline Ollama AI.',
      logo: {
        src: './src/assets/scrna-studio.svg',
        alt: 'scRNA Studio logo',
      },
      favicon: '/favicon.svg',
      social: [
        {
          icon: 'github',
          label: 'GitHub',
          href: 'https://github.com/rustlluk/scRNA-Studio',
        },
      ],
      editLink: {
        baseUrl: 'https://github.com/rustlluk/scRNA-Studio/edit/main/website/',
      },
      customCss: ['./src/styles/custom.css'],
      components: {
        Banner: './src/components/BetaBanner.astro',
      },
      head: [
        {
          tag: 'link',
          attrs: {
            rel: 'icon',
            type: 'image/png',
            sizes: '32x32',
            href: '/scRNA-Studio/favicon-32.png',
          },
        },
        {
          tag: 'meta',
          attrs: {
            property: 'og:image',
            content: 'https://rustlluk.github.io/scRNA-Studio/home-pipeline.png',
          },
        },
      ],
      sidebar: [
        {
          label: 'Getting Started',
          items: [
            { label: 'Installation & Downloads', slug: 'getting-started/installation' },
            { label: '5-Minute Quick Start', slug: 'getting-started/quick-start' },
          ],
        },
        {
          label: 'Examples & Walkthroughs',
          items: [
            { label: '10x Droplet (PBMC 3k)', slug: 'examples/pbmc3k-droplet' },
            { label: 'Plate-Based scRNA-seq', slug: 'examples/plate-workflow' },
            { label: 'Custom Plots & Pure ggplot2', slug: 'examples/custom-plots-r-code' },
          ],
        },
        {
          label: 'Guides & Reference',
          items: [
            { label: 'Offline Local AI & Biology RAG', slug: 'guides/local-ai' },
            { label: 'Bench-to-UMAP Handbook', slug: 'guides/analysis-handbook' },
            { label: 'Verification & Release Checks', slug: 'guides/verification' },
            { label: 'Troubleshooting, FAQ & License', slug: 'guides/faq' },
          ],
        },
      ],
    }),
  ],
});
