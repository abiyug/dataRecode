# dataRecode website (datarecode-site_1.3, iteration 10)

An R Markdown website for dataRecode, LLC: a landing page (`index.Rmd`) two product pages (`clearpath.Rmd`, `pathfinder.Rmd`) and six on-site Insights articles (`insights-*.Rmd`);
the look comes from `css/site.css`; the animated hero is plain JavaScript + SVG
(`js/hero.js`), so it needs no R packages to run in the browser.

## What you need
- R (4.1 or newer) and RStudio
- R packages: `rmarkdown` and `knitr`
  ```r
  install.packages(c("rmarkdown", "knitr"))
  ```
- Pandoc (bundled with RStudio). Nothing else: no Bootstrap theme, no htmlwidgets.

## Build ("knit") the site
1. Open `datarecode-site.Rproj` in RStudio (or set the working directory to this folder).
2. Either press **Knit** on `index.Rmd` (or either article) (RStudio sees `_site.yml` and builds the whole
   site), or open the **Build** pane and click **Build Website**, or run:
   ```r
   rmarkdown::render_site()
   ```
3. The finished site is written to `docs/` (`docs/index.html`, `docs/clearpath.html`, `docs/pathfinder.html`, `docs/insights-*.html` plus copies of
   `css/`, `js/` and `assets/`).

## Preview
- RStudio opens the result in the Viewer after knitting, or open `docs/index.html`
  in any browser (double-click works: every link and asset path is relative).
- For a closer match to the live site, serve the folder locally, e.g.
  `servr::httd("docs")` in R, or `python3 -m http.server --directory docs`.
- Web fonts load from Google Fonts, so you need to be online for the exact typography.

## Publish (later, when you decide)
GitHub Pages serves `docs/`: in the repo settings choose *Pages → Deploy from a branch →
main → /docs*. Commit the regenerated `docs/` folder after each build.
If GitHub Pages ever ignores a folder, add an empty file `docs/.nojekyll`.

## Files
| Path | What it is |
|---|---|
| `insights-*.Rmd` | The six Insights articles. Every page shares one sticky top bar, footer and floating Home/Top control. |
| `index.Rmd` | The landing page. Each section is a raw HTML block (```` ```{=html} ````) so pandoc passes it through untouched. Edit text here. |
| `clearpath.Rmd`, `pathfinder.Rmd` | The two product articles (same CSS/JS; front matter `article: true` skips the hero script). They link back to `index.html`. |
| `_site.yml` | Site settings: `output_dir: docs`, custom page shell, `theme: null`. |
| `_layout.html` | Minimal pandoc template: `<head>` (title, description, robots, canonical, Open Graph and X card tags from each page's front matter), fonts, CSS, and the two scripts. |
| `robots.txt`, `sitemap.xml` | Search-engine files for `https://datarecode.com/`; `render_site()` copies both into `docs/`. |
| `assets/og-card.png` | 1200×630 social preview image used by `og:image` and `twitter:image`. |
| `css/site.css` | All styling (navy `#0B2545`, paper, gold). |
| `js/hero.js` | Hero: 11 normal curves (means −5…5, sd 3) and the zigzag median (6th of 11 sorted values, as `median_qi` in the R ggdist logo code); 7 slow service slides. |
| `js/site.js` | Curve dividers and marks, scroll reveal, mobile swipers, copy buttons. |
| `assets/` | Logo, nav mark, favicons; `img/` product frames; `gallery/` charts and data art. |

## Behaviour notes
- `prefers-reduced-motion` is respected: the hero holds still, reveals and line drawing are
  skipped, smooth scrolling is off.
- All content is visible without JavaScript.
- R package cards show the description and a GitHub link only (no install steps).
- Contact is a plain email link (`mailto:`); there is no form and no form service.

## Search engines and social previews (SEO)
- Each page's front matter sets its `title`, `description`, `canonical` URL and `ogtype`; the JSON-LD block sits at the end of each `.Rmd` between `<!-- seo:begin -->` and `<!-- seo:end -->`.
- `_site.yml` turns off pandoc's `autolink_bare_uris` so the canonical URL stays plain text.
- If you add a page, give it the same front matter and add its URL to `sitemap.xml`.

## Content rules this site follows
- No model, provider or tool names (the localisation service says "open translation models").
- No IP addresses, server details or keys. Partners are "training provider" and "LMS".
- No invented numbers, clients or testimonials. Product copy for PathFinder and ClearPath is
  the approved wording, unchanged.
- Open-source descriptions come from each repository's README.

Copyright © 2016 dataRecode.com, LLC. All rights reserved.
