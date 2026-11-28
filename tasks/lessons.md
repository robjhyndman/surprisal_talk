# Lessons

- Before re-running an expensive computation copied from the book (e.g. rolling-origin model fits),
  look for the book's cached result (`~/git/OTexts/weird/rds/*.rds`, via its `cache()` helper) and reuse it.
  Tell the user up front if something will take more than a few minutes.
- When restyling fonts (or any CSS property), verify the computed style on every element type it should
  apply to (code blocks, syntax spans, output, inline code) in the rendered page, not just one of them:
  theme rules with higher specificity can silently win.
- Never load fonts (or other assets) from a CDN. Serve them locally. Fira Sans and Hack woff2 files already
  exist in `~/git/robjhyndman.com/fonts` (with `fonts.css` and licences); reuse that set (weights 400/700 only).
- Quarto loads KaTeX JS/CSS from a CDN even with `embed-resources`; bundle it locally and test with the
  network blocked.
- The editor formats on save with one sentence per line, which splits `. . .` pauses into three lines.
  Use `::: {.fragment}` divs for incremental reveals instead.
- Overflow checks on letterbox slides: content may extend into the 40px letterbox border below the
  720px slide area and is still visible. Only flag content that goes beyond that border.
- Staged figures overlaid as fragments: build every stage with the same structure (e.g. all patchwork,
  hidden parts as transparent placeholders), then check both that stages are pixel-aligned and that each
  stage looks right on its own (placeholders must not hide anything).
- Incremental code reveals (`data-steps` line numbers): screenshot every step in a headless browser
  (inject `Reveal.slide(h, 0, f)` into a scratch copy) and check that each step shows exactly the lines
  meant for it, every line is in some step, and no visible line ends in a dangling `|>`.
- The editor's panache formatter also reformats R code chunks (one pipe step per line), which can undo
  hand-tuned line joins and push slides into overflow. Protect such chunks with
  `<!-- panache-ignore-format-start -->` / `<!-- panache-ignore-format-end -->` around the chunk.
  It also realigns multi-line display maths (e.g. `cases` environments) into one long, deeply indented
  line; protect hand-laid-out `$$` blocks with the same markers.
- Don't stage the rendered slide HTML (e.g. `uconn_2026.html`, ~40 MB) or `_targets/meta/meta` in ordinary commits. Commit them once,
  only when I say the session is finished. "Commit all changes" doesn't mean the session is over.
- Words like "log" in running text (e.g. "$-$log likelihood") are deliberately kept out of maths so they
  stay in Fira Sans. Don't move them into KaTeX to fix a line break; use
  `[...]{style="white-space: nowrap"}` instead.
- After optimising SVGs (svgo), check them in place on the rendered slide in Chrome, not just with
  `rsvg-convert`: the two render differently, and svgo's convertShapeToPath turned svglite's
  transparent clip rect into a black box that only showed in the browser.
- When fitting a figure to a slide, measure where its visible content (axis title) ends in a screenshot,
  not the image's bounding box, which includes the PNG's blank margin. Grow figures until the axis title
  sits just above the progress bar.
  This applies to every figure, including ones below code or text (not just figure-only slides): never
  stop at the default slide bottom. A figure in an `.absolute` box can take a negative `bottom` to reach
  into the letterbox border; also check its blank top margin doesn't cover content above it.
- Code shown on a slide must match what the figure actually does (e.g. the colour used), even when the
  real figure code adds styling. When consecutive slides build on the same plot, write their code in the
  same form so only the changed line differs; if a new line won't fit, reshape the earlier slide's code
  too rather than only the new one.
- Chrome differs by machine: on the laptop it is a Flatpak (`com.google.Chrome`, not on PATH); on the
  desktop it is `/usr/bin/google-chrome`. Check `which google-chrome` first. Screenshot a slide with
  `<chrome> --headless --hide-scrollbars --window-size=1280,800 --virtual-time-budget=8000
  --screenshot=$HOME/<dir>/out.png "file://<path>.html#/<slide-id>"`, where `<chrome>` is
  `google-chrome` or `flatpak run --filesystem=home com.google.Chrome`. Keep both the HTML and the
  output under `$HOME` (files in the /tmp scratchpad render blank). Don't fall back to Firefox.
- To try CSS on the rendered slides without re-rendering, insert a `<style>` block before the *first*
  `</head>` of a copy of the HTML; the last one is inside an embedded script, and inserting there
  blanks the page.
- When a Quarto extension provides the feature, use its markdown syntax (classes/attributes on a span or
  div) rather than hand-writing the HTML it would produce. If a layout quirk gets in the way (e.g. a
  `<p>` margin offsetting an image), fix the quirk with CSS, not by bypassing the extension.
- Hover effects can't be verified with a synthetic `mouseover`: it skips the plotting library's own hover
  styling (e.g. ggiraph's `opts_hover`). Before adding a custom highlight, turn off any library highlight
  so only one shows, and check hit areas with `document.elementFromPoint()` just off each point.
- Interactive plots stacked as fragments: ggiraph sets `pointer-events: all` on its interactive elements,
  which on SVG ignores `visibility: hidden`, so a hidden plot on top can steal hovers in some browsers
  even when headless `elementFromPoint()` says otherwise. Disable pointer events inside
  `.fragment:not(.visible)`, and test interactive slides at the presenter's screen size (e.g.
  `--window-size=2560,1440`, Reveal scale > 1), not only at 1280×800.
- When asked to make a kind of slide consistent ("the data slides"), find every slide of that kind
  by a structural marker (e.g. every `Data from` legend card), not just the ones the user named or
  the section names you remember. Check the full list before saying it's done.
- Commits: split the session's work into one commit per logical change (splitting within a file
  where needed), not a single bundled commit. Now a global rule in `~/.claude/CLAUDE.md`.
- Body text and bullet text should be the same size, within and between slides; larger is better.
  Size paragraphs and lists with the same rule; don't size one kind of text on its own. When a slide
  overflows, first trim words (drop articles, a colon for "is", shorter phrasing) so wrapped lines fit
  on one, and propose cuts; only drop a slide to the base size (`.body-size`) as a last resort.
- Check slides at the presenter's screen size (2560x1440) as well as 1280x800, for every layout check,
  not just interactive plots: KaTeX renders relatively wider at a larger Reveal scale, so a card that
  fits at 1280x800 can spill at 2560x1440. Let a card size itself to its content (no fixed `width` on
  the `.absolute` div) unless the text is meant to wrap.
- Never start a render (`quarto render`, `make`, `tar_make`) without first checking whether one is
  already running (`pgrep -af "quarto|tar_make"`). If one is, don't render; say the edit is ready and
  let the running render pick it up or ask before re-rendering. Renders in this repo go through
  `make` (targets), not a bare `quarto render`.
