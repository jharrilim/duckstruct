// The site's top-level pages, for the navbar and the duck's side nav.

/** The site's base path without a trailing slash: `/duckstruct`. */
const base = import.meta.env.BASE_URL.replace(/\/$/, '');

export interface SiteLink {
	label: string;
	href: string;
	/** Whether a page at `pathname` belongs to this link. */
	current: (pathname: string) => boolean;
}

const under = (...prefixes: string[]) => (pathname: string) =>
	prefixes.some((p) => pathname.startsWith(`${base}${p}`));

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

export const guide: SiteLink = {
	label: 'Guide',
	href: `${base}/guide/intro/`,
	current: under('/guide/'),
};

export const docs: SiteLink = {
	label: 'Docs',
	href: `${base}/docs/syntax/`,
	current: under('/docs/'),
};
