// The site's top-level pages, for the navbar and the duck's side nav.
import type { StarlightRouteData } from '@astrojs/starlight/route-data';

/** The site's base path without a trailing slash: `/duckstruct`. */
const base = import.meta.env.BASE_URL.replace(/\/$/, '');

export interface SiteLink {
	label: string;
	href: string;
	/** Whether a page at `pathname` belongs to this link. */
	current: (pathname: string) => boolean;
}

const under = (prefix: string) => (pathname: string) => pathname.startsWith(`${base}${prefix}`);

export const home: SiteLink = {
	label: 'Home',
	href: `${base}/`,
	current: (pathname) => pathname === `${base}/` || pathname === base,
};

export const playground: SiteLink = {
	label: 'Playground',
	href: `${base}/playground/`,
	current: under('/playground'),
};

export const benchmarks: SiteLink = {
	label: 'Benchmarks',
	href: `${base}/benchmarks/`,
	current: under('/benchmarks/'),
};

/** A section of pages: its sidebar groups are listed under it in the menus. */
export interface Section extends SiteLink {
	/** The URL prefix its pages are under, after the base: `/guide/`. */
	prefix: string;
}

export const guide: Section = {
	label: 'Guide',
	prefix: '/guide/',
	href: `${base}/guide/intro/`,
	current: under('/guide/'),
};

export const docs: Section = {
	label: 'Docs',
	prefix: '/docs/',
	href: `${base}/docs/syntax/`,
	current: under('/docs/'),
};

export const blog: Section = {
	label: 'Blog',
	prefix: '/blog/',
	href: `${base}/blog/`,
	current: under('/blog/'),
};

export const sections = [guide, docs, blog];

/** The section a page at `pathname` is in, if any. */
export const sectionOf = (pathname: string) => sections.find((s) => s.current(pathname));

type Entry = StarlightRouteData['sidebar'][number];
export type PageLink = Extract<Entry, { type: 'link' }>;

const pagesIn = (entries: Entry[]): PageLink[] =>
	entries.flatMap((e) => (e.type === 'link' ? [e] : pagesIn(e.entries)));

const inSection = (section: Section) => (link: PageLink) =>
	link.href.startsWith(`${base}${section.prefix}`);

/** A section's pages, in sidebar order. */
export const sectionPages = (sidebar: Entry[], section: Section) =>
	pagesIn(sidebar).filter(inSection(section));

export interface MenuGroup {
	/** The sidebar group's label, or none when the section has just one group. */
	label?: string;
	pages: PageLink[];
}

/** A section's pages grouped as in the sidebar config (`astro.config.mjs`). */
export function sectionGroups(sidebar: Entry[], section: Section): MenuGroup[] {
	const groups = sidebar
		.map((e) => ({
			label: e.type === 'group' ? e.label : undefined,
			pages: pagesIn([e]).filter(inSection(section)),
		}))
		.filter((g) => g.pages.length > 0);
	return groups.length === 1 ? [{ pages: groups[0].pages }] : groups;
}
