# Albert Fradera Sola - personal website

Source for [afraderasola.github.io](https://afraderasola.github.io/), built with
HugoBlox and deployed automatically through GitHub Pages.

## Editing the website

- Personal profile, experience, education, and skills: `data/authors/me.yaml`
- Homepage structure and text: `content/_index.md`
- Publications: `content/publications/`
- Projects: `content/projects/`
- Downloadable CV: `static/uploads/albert-fradera-sola-cv.pdf`
- Navigation: `config/_default/menus.yaml`

## Local preview

The required Hugo version is recorded in `hugoblox.yaml`. With Hugo Extended and
pnpm installed:

```sh
pnpm install
hugo server --disableFastRender
```

Open the local URL printed by Hugo. Generated files under `public/` and
`resources/` are intentionally ignored and must not be committed.

## Publishing

Every push to `main` runs the build workflow and deploys the resulting clean
`public/` directory to GitHub Pages. Pull requests run the same build as a check
without changing the live website.

In the repository settings, GitHub Pages must use **GitHub Actions** as its source.

## Updating publications

Publication pages are ordinary Markdown files. A `publications.bib` file can also
be added at the repository root; the publication-import workflow will convert it
into a pull request for review.

## Maintenance

The scheduled upgrade workflow checks HugoBlox updates weekly and opens a pull
request. Review the website preview before merging dependency upgrades.
