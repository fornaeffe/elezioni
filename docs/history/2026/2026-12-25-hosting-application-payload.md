# Include built pages and public assets in the hosting payload

The 0.2.0 build contained the politics guide and favicon, but production staging
used a fixed four-route list and copied no public assets outside the data graph.
Consequently both files were excluded despite being present in the merged code.
The hosted navigation check repeated the old four-route selection and missed
the omission. See [publication evidence](2026-12-25-release-0.2.0-publication.md).

Staging now discovers HTML pages from the completed build outside `data/`,
compiled `_app` files, and public resources declared under `static/` outside
`data/`. Public resources must exist in the build. Selected source maps still
fail. All data files continue to require the existing pinned production graph,
including its transitive checksum validation; unrelated data versions and other
build byproducts remain excluded. New pages and public assets no longer require
editing an allowlist.

The focused payload regression covers a future route, the guide, favicon and a
nested image, exclusion of stale data and research byproducts, a missing public
asset and source-map rejection. The hosted navigation smoke now exercises guide
direct loads/refreshes and checks the favicon response status, MIME type and SVG
content. This runs on both staged and public sites.

Verification: all three payload tests passed and `npm run check:data` passed.
Rebuilt the application at `/elezioni` after finding that the previous local
build lacked a currently pinned asset. Production staging then succeeded with
both `politics/guide/index.html` and `favicon.svg` present (113,224,609 bytes
total). The focused Chromium `Pages direct routes` test passed against that
exact staged tree, including guide refreshes and the SVG response check.
Evidence is in ignored `data/derived/hosting-payload-pages-fix/`, including
`build.log`, `browser.log`, browser output and the staged `site-current/`.
`git diff --check` passed. No full acceptance,
commit or publication was performed. Luca must rerun the documented hosting
gate on the committed candidate and publish the corrected payload; the existing
`v0.2.0` publication is not changed by local edits.
