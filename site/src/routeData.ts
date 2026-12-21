// The guide (/guide/) and the docs (/docs/) are separate sections, whose pages are listed
// in the duck's side nav (docked beside the page on wider screens) rather than Starlight's
// sidebar. Previous/next links stay within a page's section.
import { defineRouteMiddleware } from '@astrojs/starlight/route-data';
import { sectionOf, sectionPages } from './components/siteLinks';

export const onRequest = defineRouteMiddleware((context) => {
	const route = context.locals.starlightRoute;
	const section = sectionOf(context.url.pathname);
	if (!section) return;
	// The sidebar's pages are in the menus; `route.sidebar` stays whole for them to read.
	route.hasSidebar = false;

	// Previous and next, within the section. A page's frontmatter can still set its own.
	const pages = sectionPages(route.sidebar, section);
	const here = pages.findIndex((l) => l.isCurrent);
	if (here === -1) return;
	const { prev, next } = route.entry.data;
	if (prev === undefined) route.pagination.prev = pages[here - 1];
	if (next === undefined) route.pagination.next = pages[here + 1];
});
