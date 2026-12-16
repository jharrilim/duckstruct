import { defineCollection } from 'astro:content';
import { z } from 'astro/zod';
import { docsLoader } from '@astrojs/starlight/loaders';
import { docsSchema } from '@astrojs/starlight/schema';

export const collections = {
	docs: defineCollection({
		loader: docsLoader(),
		schema: docsSchema({
			// A blog post's date (`blog/`): the blog's index lists posts by it, newest first.
			extend: z.object({ date: z.coerce.date().optional() }),
		}),
	}),
};
