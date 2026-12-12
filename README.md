[![Daily generate](https://github.com/brickfrog/verbum-diei/actions/workflows/daily.yml/badge.svg?branch=master)](https://github.com/brickfrog/verbum-diei/actions/workflows/daily.yml)

# verbum-diei

Daily “Word of the Day” (Vatican News RSS) rendered as a static page with:
- scripture text from a public-domain translation (Douay-Rheims 1899 American Edition / `DRA`, stored locally)
- LLM marginalia + line-referenced commentary (optional; runs once per day)
- liturgical observances (local calc via `romcal`)
- Hours of Prayer sourced via `breviarium` (Spanish source text; optional English translation at build time)

## Illuminations

Each daily page selects an illustration from [the SVG artwork](public/illuminations.svg) using the stored romcal season and primary celebration. Feast keys override the seasonal illustration. To add one, give a new group in the SVG the class `seal` and a unique ID, then map the celebration key to that ID in `emblemFor` in [Site.purs](src/VerbumDiei/Site.purs). The central disc has radius 50 and is centered at the origin.

EB Garamond and UnifrakturCook are served locally under the [SIL Open Font License](public/fonts/). With JavaScript disabled, the calendar, readings, verse links and all seven prayers remain available.

## Setup

- Install deps: `bun install`
- Optional: set `OPENAI_API_KEY` to enable marginalia + commentary
- Defaults to `VERBUM_OPENAI_MODEL=gpt-5.2` (override with `VERBUM_OPENAI_MODEL` or `OPENAI_MODEL`)

## Generate today

- `bun run generate`
- Pick a specific date (YYYY-MM-DD): `bun run generate -- --date 2025-12-13`

Outputs:
- `public/index.html` (newest archived date, including after a backfill)
- `public/d/YYYY-MM-DD/index.html` (static permalink for each day)
- `public/YYYY-MM-DD/index.html` (legacy date route)
- `public/archive/index.html`
- `public/data/archive.json`
- `public/data/YYYY-MM-DD.json`

## Bible text source

- Stored in `assets/bible/dra1899.json` (public domain; derived from Project Gutenberg eBook #8300).
- To rebuild it: `curl -fsSL -o scripts/dra1899.source.txt https://www.gutenberg.org/cache/epub/8300/pg8300.txt && node scripts/build-dra1899.mjs`

## Acknowledgements

- Vatican News RSS for the daily reading references.
- `romcal` for liturgical calendar metadata.
- `breviarium` for Hours of Prayer source texts.

## Preview

- `bun run serve` then open `http://localhost:5173`
- specific day: `http://localhost:5173/?date=2025-12-23`
- archive: `http://localhost:5173/archive/`

## Publish (GitHub Pages)

- Create a repository secret `OPENAI_API_KEY` (optional; only needed for LLM output).
- Run the workflow once (`Actions` → `Daily generate` → `Run workflow`) to create/update the `gh-pages` branch.
- Configure Pages to deploy from the `gh-pages` branch (root).
- `.github/workflows/daily.yml` runs daily, generates the site, and publishes `public/` to `gh-pages` (keeping `master` free of generated artifacts).

### Missing-only recovery

The daily UTC cron is unchanged. A manual run with `date` and `missing_only`
only builds that absent date. After taking the same publishing lock as cron
and checking out `gh-pages`, it skips if any artifact for the date already
exists. An ordinary manual run (the default) remains available for deliberate
corrections and citation overrides.

An independent morning check can request the same missing-only run by updating
`.github/verbum-recovery-date` on `verbum-watchdog` to the exact feed date. That
branch is a signal, not a source branch: the workflow builds `master`. The
monitor should check the dated artifacts, in-flight runs, and the Vatican
feed first. A date already requested on the signal branch is not retried
automatically. Run `bash scripts/test-missing-edition.sh` to test the guard.
