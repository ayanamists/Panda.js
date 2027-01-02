import { defineCollection, z } from 'astro:content';
import { glob } from 'astro/loaders';

const stringList = z
  .array(z.string())
  .nullish()
  .transform((v) => v ?? []);

const posts = defineCollection({
  loader: glob({
    pattern: '**/*.{zh-cn,en,ja}.md',
    base: './src/content/posts',
    // Preserve dots in `<slug>.<locale>.md` (default Astro glob strips dots).
    generateId: ({ entry }) => entry.replace(/\.md$/i, ''),
  }),
  schema: z.object({
    title: z.string(),
    date: z
      .union([z.date(), z.string()])
      .transform((v) => (v instanceof Date ? v : new Date(v))),
    draft: z.boolean().nullish().transform((v) => v ?? false),
    author: z.string().nullish().transform((v) => v ?? ''),
    categories: stringList,
    tags: stringList,
    math: z.boolean().nullish(),
    layout: z.string().nullish(),
    bibliography: z.string().nullish(),
    'citation-style': z.string().nullish(),
  }),
});

export const collections = { posts };
