# Versioned source mirror

## Contract and scope

[`data/source-mirrors.json`](../data/source-mirrors.json) selects the repository,
release tag and ten source IDs. Asset names are the source `path` values from
[`data/source-manifest.json`](../data/source-manifest.json), which remains the
authority for official URLs, byte lengths and SHA-256. The mirror configuration
is acquisition metadata, outside the observation/provenance manifests.

GitHub development and release preparation select `ELEZIONI_SOURCE_ORIGIN=mirror`.
Only configured sources use release assets; all other sources retain upstream
URLs. Local commands default to `upstream`; set the same variable to use the
mirror locally. Verified local caches and repository snapshots keep their existing
precedence. Upstream headers are not sent to the mirror. Transport failures keep
the bounded retry policy; missing assets and checksum failures stop preparation
without an upstream fallback. Logs identify the actual acquisition URL.

The release must be public: the downloader uses anonymous HTTPS and requires no
new workflow secrets or write permissions. A cold runner downloads original bytes
from this release and regenerates production assets; it restores no source or
model cache. Changes to implementation code can still change implementation/cache
identities and require fresh acceptance.

## Publish version 3

Publish **before pushing the mirror configuration change** to `main`/`migrazione`, because
push acceptance immediately uses the mirror. Release publication and site
publication are separate operations. Version 3 includes all seven version 2 assets
plus the ISTAT municipal registry, legal population and fine geography originals.
Upload all ten assets to the new release; keep the published version 1 and 2
releases and their assets unchanged.

First, from `web/`, verify the ten existing local files:

```powershell
npm run data:mirror -- local
```

This must report ten verified sources and 111,980,640 bytes. A missing or corrupt
file fails; acquire a reviewed copy before continuing. Attach these exact files
from `data/sources/`, without renaming or repacking:

| Asset | Bytes |
| --- | ---: |
| `camera-a1.xlsx` | 286052 |
| `camera-a2.xlsx` | 20659 |
| `senato-b1.xlsx` | 281160 |
| `senato-b2.xlsx` | 16192 |
| `electoral-geography-2022.zip` | 98007281 |
| `bolzano-annex-4.html` | 2798 |
| `bolzano-annex-5.html` | 21258 |
| `municipalities-2021.json` | 3410103 |
| `legal-population-2021.csv` | 545204 |
| `submunicipal-geography-2021.zip` | 9389933 |

### GitHub CLI (PowerShell)

From the repository root, with `gh` authenticated and a local HEAD already present
on GitHub, create a draft with all ten assets. The tag identifies this source
snapshot; it is separate from application release tags. No local tag or Git push
is required by these commands.

```powershell
$mirrorTarget = git rev-parse HEAD
$mirrorAssets = @(
  'data/sources/camera-a1.xlsx',
  'data/sources/camera-a2.xlsx',
  'data/sources/senato-b1.xlsx',
  'data/sources/senato-b2.xlsx',
  'data/sources/electoral-geography-2022.zip',
  'data/sources/bolzano-annex-4.html',
  'data/sources/bolzano-annex-5.html',
  'data/sources/municipalities-2021.json',
  'data/sources/legal-population-2021.csv',
  'data/sources/submunicipal-geography-2021.zip'
)
gh release create sources-geography-2022-v3 @mirrorAssets --repo fornaeffe/elezioni --target $mirrorTarget --draft --latest=false --title 'Geography source mirror v3' --notes-file docs/releases/sources-geography-2022-v3.md
```

Check that creation/upload succeeded and the draft contains all ten assets:

```powershell
gh release view sources-geography-2022-v3 --repo fornaeffe/elezioni --json isDraft,assets,url
```

Then publish:

```powershell
gh release edit sources-geography-2022-v3 --repo fornaeffe/elezioni --draft=false --latest=false
```

If an upload was interrupted, inspect the existing draft and use `gh release upload`
for missing assets; do not recreate or overwrite a published version.
See [`gh release create`](https://cli.github.com/manual/gh_release_create).

### GitHub website alternative

1. Open [repository releases](https://github.com/fornaeffe/elezioni/releases)
   and choose **Draft a new release**.
2. Create tag **`sources-geography-2022-v3`**, targeting an already pushed
   commit containing the reviewed source manifest.
3. Use title **Geography source mirror v3** and paste the contents of
   [the prepared notes](releases/sources-geography-2022-v3.md).
4. Attach the ten files listed above. Leave **Set as latest release** unchecked;
   this is a data release, separate from the application release.
5. Save a draft, check all ten uploads have completed, then publish the release.

Creating the draft before publication also supports repositories with immutable
releases enabled. See [GitHub's release instructions](https://docs.github.com/en/repositories/releasing-projects-on-github/managing-releases-in-a-repository).

## Verify publication and run acceptance

After publication, from `web/`:

```powershell
npm run data:mirror -- remote
```

This downloads all ten assets anonymously and verifies size and SHA-256 against
the original manifest, independently of local caches. It writes no files and runs
no generation or acceptance. It must report ten verified sources; drafts are not
available to this anonymous download. Example asset URL:

`https://github.com/fornaeffe/elezioni/releases/download/sources-geography-2022-v3/camera-a1.xlsx`

After this passes, commit/push the repository changes and manually dispatch
**Hosting reassessment and Pages** on the desired revision with **publish=false**.
Follow the [hosting procedure](hosting.md) for subsequent site publication.
Keep the full cold/warm campaign user-launched.

## Updating the mirror

Before selecting another release after a hosted download failure, run
[source diagnostics](source-diagnostics.md) to collect failures across every
production source in one GitHub job. The diagnostic run does not change this
mirror configuration or publish assets.

Preserve published tags/assets. For a new acquisition version, publish a new
release tag, verify its bytes, then change `data/source-mirrors.json`. Upstream
data changes additionally require the normal source-manifest review and downstream
regeneration. Never update checksums just to accept an unexpected asset.
