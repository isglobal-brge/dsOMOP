# dsOMOP website

This React site is published at <https://isglobal-brge.github.io/dsOMOP/>.
The `web` branch contains the source; `gh-pages` contains the production build.
Hash-based routes keep saved links working on GitHub Pages.

## Build locally

Use Node.js and npm in user space:

```sh
npm ci
npm run build
```

The build is written to `build/` with the `/dsOMOP/` public path. Preview it
under that path to check assets and navigation. `npm start` runs the development
server. The checked-in `App.test.js` is the original Create React App placeholder;
website verification should exercise the rendered routes, mobile navigation and
outbound links against the production build.

## Update content

- `src/siteContent.js` holds the paired package release and shared links.
- `About.js` describes the supported workflows and privacy model.
- `PackageInfo.js` provides role-specific installation and upgrade steps.
- Keep wording aligned with the package READMEs and verify book chapter URLs.
- Preserve the funding statements and logo in `Acknowledgements.js`.

For a release, review the production build at desktop and phone widths, then
copy the **contents** of `build/` into a separate worktree based on `gh-pages`,
removing obsolete generated assets. Commit the source and generated site
separately. Publishing either branch is a separate maintainer action; building
the website does not publish it.
