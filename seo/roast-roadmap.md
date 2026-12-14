# SEO Roast Roadmap: almightylisp.com (2026-12-14)

Verdict: crawlers can get in fine, but nothing tells them which pages matter. The site had no sitemap and no canonical tags, `www.` served a second copy of every page, and the free book (your best search asset and your sales funnel) had generic all-caps titles, no descriptions and no link to buy.

Money pages: `/book/essentials` and its 16 chapters, which lead to the ebook ($5, Gumroad) and the hardcover ($50, Amazon). The theme packs are on Gumroad too. Conversions happen off-site, so the job of these pages is to rank and then send readers to the store.

| # | Tier | Issue | Revenue impact | Fix | Owner | Status |
|---|---|---|---|---|---|---|
| 1 | REVENUE | `www.almightylisp.com` serves a full duplicate of the site, and its `og:url` points at www (Caddy proxies `*.almightylisp.com` to the app) | Links and rankings get split between two hosts | Caddy 301 from every non-apex host to the apex; canonical and `og:url` now always use the configured origin | agent / Micah deploys Caddyfile | shipped in branch, **Caddyfile must be copied to the server** |
| 2 | REVENUE | No `/sitemap.xml`, no `/robots.txt` | New articles and the 16 chapters rely on link discovery alone; Bing and AI search have no list of pages | `robots.txt` is a magazine route. The sitemap is Shiso's `shiso-sitemaps` module: a `/sitemap.xml` index with three sections (pages, articles, book), defined in each module's `sitemaps.lisp`. `src/main.lisp` now loads after the modules, so Shiso knows every module's mount prefix before its first request | agent | shipped in branch |
| 3 | REVENUE | Book pages had no description, canonical or link-preview tags | Search results and link previews show whatever text the engine picks | Per-chapter description in `src/modules/book/catalog.lisp`, added at serve time so a new HTML export keeps it. Titles stay as the book has them, with the site named "Almighty Lisp" instead of "ALMIGHTYLISP.COM" | agent | shipped in branch |
| 4 | REVENUE | The book's landing page had no prices and no buy links; only the homepage sold the book | Readers of the free book never see the $5 or $50 editions | "Read it free, or keep a copy" block above the TOC, plus `Book` JSON-LD with both offers. Prices now live in one constant used by the homepage cards too | agent | shipped in branch |
| 5 | REVENUE | Stale chapter copies returned 200 (`project-money-library`, `project-accounting-library`, `getting-started-w-doom-emacs-lisp`, `/book/essentials/index`) | Old, different versions of chapters competing with the current ones | 301 to the current chapter. `QUICK-REFERENCES` (unlinked) is now `noindex` | agent | shipped in branch |
| 6 | REVENUE | No buy path on the chapter pages themselves | Someone who lands on a chapter from search reads it and leaves | "Buy the Book" section (ebook $5, hardcover $50) in the sidebar of every book page | agent | shipped in branch |
| 6b | REVENUE | Chapter titles don't name the language ("THE LOOP MACRO - Almighty Lisp") | Searches like "common lisp loop macro" match the title less well than competitors' | Optional: work "Common Lisp" into chapter titles, in the book's source | Micah | your call |
| 7 | REVENUE | Indexation is unverified: no Search Console data in this roast | We don't know which chapters Google has indexed | Verify the domain in Google Search Console and Bing Webmaster Tools, submit `https://almightylisp.com/sitemap.xml`, and inspect `/book/essentials/the-loop-macro` | Micah | next |
| 8 | COMPOUNDING | Article pages have no `BlogPosting` JSON-LD (author, datePublished) | AI answers and rich results have less to attribute | Add JSON-LD in `ac-magazine-document` from the article's share data | agent | later |
| 9 | COMPOUNDING | Authority not measured (no Ahrefs/DataForSEO access) | Unknown whether links are the bottleneck for the chapter keywords | Pull referring domains for the site and for 3 sites ranking for "common lisp loop" and "common lisp macros"; the gap becomes the link target | Micah | later |
| 10 | COMPOUNDING | No `llms.txt` | AI assistants have no short summary of the book, its chapters and prices | A `/llms.txt` route that reads `book/catalog.lisp`, so prices can't drift | agent | later |
| 11 | HYGIENE | Leftover scaffold pages are public: `/article`, `/article/create`, `/author`, `/author/create`, `/css-variable-test` | No ranking cost (now disallowed in robots.txt). **`/article/create` renders posted org text as raw HTML without auth** | Remove the unused `article`/`author` modules and the CSS test route, or put them behind admin | Micah | next (security) |

Not applicable: locale sprawl (English only), SafeSearch (no user-generated media), programmatic templates (none), soft 404s (unknown paths already return 404).

Unverified, AI crawler access: GPTBot, ClaudeBot, PerplexityBot and Bingbot user agents got 200, but that test came from a normal IP with a spoofed user agent, and Cloudflare identifies real crawlers by IP. Check Cloudflare → Security → Bots ("Block AI bots", AI Crawl Control) and Security Events for blocked or challenged GPTBot, OAI-SearchBot, ClaudeBot and PerplexityBot. (Cloudflare's managed robots.txt is off: `/robots.txt` was a 404 at the edge.)

Deploy order matters. Cloudflare keeps pages, www's included, for 30 days, and a cached page never reaches Caddy. On the server:
1. Copy `Caddyfile` to `/etc/caddy/Caddyfile`, run `caddy validate --config /etc/caddy/Caddyfile`, then `sudo systemctl reload caddy`. (It wasn't validated locally because Caddy isn't installed here. Also check that no other subdomain is meant to serve something of its own, since every non-apex host now redirects.)
2. Then `make update`, which purges Cloudflare. If the binary is already deployed, run `make purge` after the Caddy reload.

## Fluff (ignore until rows above ship)
- `/archive` and `/intel` have no `<h1>`.
- Book pages load Google Fonts and `_hyperscript` from third-party CDNs (render-blocking).
- The theme-select dropdown on book pages has no visible label.
