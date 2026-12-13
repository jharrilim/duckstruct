// The guide (/guide/) and the docs (/docs/) are separate sections: each page's sidebar
// shows only its own section's groups, and previous/next links stay within it.
import { defineRouteMiddleware, type StarlightRouteData } from '@astrojs/starlight/route-data';

type Entry = StarlightRouteData['sidebar'][number];
type Link = Extract<Entry, { type: 'link' }>;

const base = import.meta.env.BASE_URL.replace(/\/$/, '');
const sections = ['/guide/', '/docs/'];

const links = (entries: Entry[]): Link[] =>
	entries.flatMap((e) => (e.type === 'link' ? [e] : links(e.entries)));

export const onRequest = defineRouteMiddleware((context) => {
	const route = context.locals.starlightRoute;
	const section = sections.find((s) => context.url.pathname.startsWith(`${base}${s}`));
	if (!section) return;
	const ours = (e: Entry) => links([e]).some((l) => l.href.startsWith(`${base}${section}`));
	route.sidebar = route.sidebar.filter(ours);

	// Previous and next, within the section. A page's frontmatter can still set its own.
	const all = links(route.sidebar);
	const here = all.findIndex((l) => l.isCurrent);
	if (here === -1) return;
	const { prev, next } = route.entry.data;
	if (prev === undefined) route.pagination.prev = all[here - 1];
	if (next === undefined) route.pagination.next = all[here + 1];
});
