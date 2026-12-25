# The documentation site

The pages are Markdown, in `pages`. The reference is made from the libraries'
docstrings. To build the site and look at it, from this folder:

```bash
clojure -X build/site
```

```bash
python3 -m http.server -d target/site
```

The build fails if a link between pages goes nowhere, or if the game in
`pages/first-game.md` doesn't build. To add a page, also add it to `nav` in
`build.clj`.

On `main`, `.github/workflows/site.yml` publishes it to GitHub Pages, with the
hot-swap demo (`games/live`) in its `demo` folder.
