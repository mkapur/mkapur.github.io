# How to update this site

Day-to-day edits happen in three YAML files in `data/`: `projects.yml`, `publications.yml` and `cv.yml`. You shouldn't need to touch HTML.

## Projects (homepage cards): `data/projects.yml`

- **At most 3 active projects** (one row on the homepage). To add a new one, retire an existing one to `status: past` first.
  Past projects are listed at the bottom of the CV page.
- **New project:** copy an existing block and edit it. Required: `id`, `title`, `path` (external link),
  `image`, `image-alt`, `subtitle` (your role), `description` (1–2 short sentences), `categories` (about 3), `status`, `date`.
- **Image:** `images/projects/<id>.png`, 1200×675 (16:9), under 300 KB, **transparent background** so it works in dark and light mode.
  Images are shown uncropped.
- **Regenerating the images:** edit `images/projects/src/make_project_images.py` (or the SVGs it writes), then run it.
  It converts SVG → PNG with `rsvg-convert` (`brew install librsvg`). The palette is the site's, plus gold `#d19a2a`,
  which is used only in these images.
- Cards are sorted by `date`, newest first.

## Publications: `data/publications.yml`

- **New paper or report:** copy a block. `type` is one of `peer-reviewed`, `preprint`, `assessment`, `technical-report`.
  `status` is one of `published`, `preprint`, `in-review`, `hidden`.
- **Links:** `links:` is a list of `{label: DOI, url: "https://doi.org/..."}`. Labels: `DOI`, `PDF`, `Report`, `arXiv`, `Code`.
  If there's no link, leave out `links`.
- **Not public yet:** use `status: hidden`. Hidden entries never render.
  **This repo is public, so anything committed here can be read on GitHub.** Keep unannounced work on a local-only branch
  until it's posted.
- **Where entries show up:**
  - `preprint` → "Papers & preprints" on the Publications page with a Preprint tag (the homepage no longer lists preprints)
  - `in-review` → "Papers & preprints" on the Publications page with an In review tag
  - `published` → the Publications section that matches its `type`
- **Preprint is published:** change `status` to `published`, set `type: peer-reviewed`, and add the DOI link.
  It stays in "Papers & preprints" but loses its tag.
- Run `Rscript scripts/check_publications.R` to print counts per type and status.

## Writing & Talks

- **New blog post:** add a folder in `posts/` as before. Put `categories: [writing, <topic>]` in its front matter.
  Current topics: `fisheries`, `ML diagnostics`, `career`, `AI for science`.
- **New talk:** add a page in `media/` with `categories: [talks and videos]`. Use `[podcast]` or `[press]` for those.

## CV: `data/cv.yml`

- One flat list. Each entry has a `section` (`positions`, `education`, `leadership`, `awards`) and a `sort` value (education shows no dates)
  (newest first, e.g. the start year). The field reference and fake examples are in the comments at the top of the file.
- `details` is an optional list of bullet lines (`leadership` also accepts a single string).
- Rendered by `_templates/cv-list.ejs`. A section with no entries shows just its heading.
- PDF: put `cv.pdf` in the repo root and uncomment the `<!-- [Download PDF](cv.pdf) -->` line in `cv.qmd`.

## Look and feel

- **Colors:** `theme-dark.scss` (default mode) and `theme-light.scss` (toggle). Each file defines the palette once
  (`$mk-bg`, `$mk-text`, `$mk-muted`, `$mk-accent`, `$mk-border`) and exposes it as `--mk-*` CSS variables.
  `styles.css` uses only those variables, so change colors in the two `.scss` files, never in `styles.css`.

  | role | dark | light |
  |---|---|---|
  | background | `#1c1c1d` | `#ffffff` |
  | text | `#e8e8e8` | `#1c1c1d` |
  | muted | `#9a9a9a` | `#6c6c6c` |
  | accent | `#2698ba` | `#1d7a96` (darker, for contrast on white) |
  | borders | `#333335` | `#e5e5e5` |

- **Fonts and layout:** `theme-common.scss` (Roboto, light headings, 900px content column).
- **Dark by default:** in `_quarto.yml`, `dark` is listed first under `theme`, and `respect-user-color-scheme: false`.
  A visitor's toggle choice is remembered in their browser.
- Templates: `_templates/pub-list.ejs` (publication tables) and `_templates/cv-list.ejs` (CV rows). Quarto passes
  template output through Markdown, so keep their HTML unindented with no blank lines.

## Preview and publish

GitHub Pages serves the `docs/` folder on the `master` branch. There's no GitHub Action.

```bash
# preview locally; output goes to _preview/ (gitignored), so docs/ stays untouched
quarto preview --output-dir _preview

# publish
quarto render            # writes docs/
git add -A && git commit -m "Update site"
git push origin master   # live within a minute or two
```

Notes:
- Edits to `data/*.yml` don't always refresh in `quarto preview`. If a listing disappears or looks stale,
  restart the preview.
- Work on a branch, and render `docs/` only when you're about to merge to `master`. Anything in `docs/` on `master` is live.
