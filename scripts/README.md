# scripts

Helpers that sit beside the library: corpus preparation for the Haskell ingestion
pipeline, a transcription aid, machine setup, and the CI checks.

## export_ycacl.R

Purpose:
- Scan every YCACL CSV and take each piece's composer from the metadata file (falling back to the parent directory name), written as given; `stack run` normalises names later with `slug` (`Harmonic.Rules.Import.Merge`).
- Parse note tokens while preserving accidentals and octave signs so spellings like `B-1` versus `B--1` stay distinct.
- Sort pitch classes from low to high, remove upper-register doublings, and infer the true bass fundamental for each slice.
- Promote ultra-low pedals that simply double the same pitch class (within two octaves) so the exported `fundamental` column reflects the harmonic root rather than a repeated drone.
- Filter to harmonically useful slices (3–7 distinct pitch classes after doublings are removed) and emit `composer,piece,order,pitches,fundamental` rows.

Key knobs:
- `allowed_composers` (top of the script) is empty, which exports every composer; list composer keys (lower-case, alphanumerics only) to restrict a run.
- `max_voices` defaults to 7 via the CLI but can be overridden when calling the script.

Usage:
```bash
Rscript scripts/export_ycacl.R ../musicdata/YCACL ../musicdata/YCAC-metadata.csv/YCAC-metadata.csv data/artefacts/ycacl_sequences.csv
```
The ingestion modules expect the output file at
`data/artefacts/ycacl_sequences.csv` (the path is defined once, as
`ycaclArtifactPath` in `src/Harmonic/Config.hs`). `data/artefacts/` is
gitignored — the export is a large derived file, regenerated rather than
distributed. The script creates the directory if it does not exist.

---

## export_graph.sh

Exports the composer graph as a single-file archive for publication.

The dump is produced by hand rather than in CI: it needs a populated Neo4j, and at about
100 MB it has no business moving through GitHub Actions. It is published to a
dedicated `corpus-v3` release so one stable URL serves every code release — replace the
asset under the same tag and filename and existing links keep working.

```bash
scripts/export_graph.sh [output-dir]     # default: out/ (gitignored)
```

Prints the size, a SHA256, the `gh release` upload command, and the matching `load`
command for users.

**Syntax note:** this stack runs Neo4j 5.26, which uses `neo4j-admin database dump` /
`neo4j-admin database load` (the bare `neo4j-admin dump` form is 4.x). The database must
be offline for a dump, so the script stops the container and restarts it via a trap.

---

## install-macos.sh, install-linux.sh

Machine setup: one idempotent script per platform, the same eleven steps in each
(dependencies, GHC, the agent-guidance stub, build, the SuperCollider class, editor
snippets, package and patches, settings, launcher, object cache, optional graph), and a
step 0 on macOS that links `~/.stack/global-project`. `--check` reports
without writing; `--no-build` and `--with-graph` as named. They install no system
packages and never edit shell files. `documents/PORTING_NOTES.md` records what each
port found.

`pulsar-apply-patches` re-applies the local edits to the tidalcycles and atom-hydra
packages that `ppm install` wipes (step 7; `--check` names the missing ones and writes
nothing); `pulsar_config.py` writes the `tidalcycles:`
settings into `~/.pulsar/config.cson` and copies every other line through unchanged
(step 8); `tidal-monitor/listener.py` is the console mirror and bar panel on
127.0.0.1:5151, started by `livecode` on Linux.

## ci/

Checks used by `.github/workflows/ci.yml`. Every one runs locally too — the point is that
a failure is reproducible on your machine, not only in a runner.

| script | what it guards |
|---|---|
| `check_guide.py` | Type-checks every code block in `live/USER_GUIDE.tidal` against the real library |
| `check_corpus.py` | Type-checks a fixed list of performance files (catalogues, drum patterns, `live/examples/`, and `live/local` files when present) against the real library, block by block, without evaluating them. A parse error, a type error or a name no checked file binds fails, named by file and block; a missing tracked file is an error |
| `check_alternatives.py` | Switches in every commented alternative of `live/USER_GUIDE.tidal` and `live/examples/`, one at a time, and type-checks the result through the same session |
| `check_lockstep.py` | `USER_GUIDE.md` and `live/USER_GUIDE.tidal` agree section for section and example for example, and every code block on the page is in the file; `--videos` lists the examples still waiting for a clip |
| `check_snippets.py` | The prefix index in `USER_GUIDE.md` matches `live/system/pulsar/snippets.cson`, and no snippet body holds a `$name` that Pulsar would expand to nothing |
| `check_links.py` | Relative links in the public docs resolve to **tracked** files |
| `check_haddock.py` | Haddock coverage and markup baselines from the documentation pass |
| `extract_guide_blocks.py` | Helper for `check_guide.py`; also useful standalone for inspecting the payload |
| `changelog_slice.py` | Prints one `CHANGELOG.md` section, used for release notes |
| `release_notes_appendix.md` | Boilerplate appended to generated release notes |

Run them all:

```bash
for s in lockstep snippets links guide corpus alternatives haddock; do python3 scripts/ci/check_$s.py; done
```

### How check_guide.py works

The guide is cumulative — later sections use bindings from earlier ones (`s`, `start`,
`tempo`, `form`). So every code block is spliced into a **single `do` block** and *bound*,
never forced: GHC type-checks the whole thing with types flowing exactly as they would in
a live session, and nothing executes.

Nothing executing is deliberate. The guide is graph-first — its examples use `seek "*"`,
so running them would need Neo4j. Type errors are the drift that actually matters here
(renamed functions, changed signatures), and those need no database.

Tidal boots headlessly for this: `midi = s "thru"` in `live/BootTidal.hs` is an OSC
control name, not a hardware binding, and `cEnableLink` is `False`. No SuperCollider, no
MIDI device, no audio hardware.

Errors are reported at their real `live/USER_GUIDE.tidal` line with the enclosing section
name. Pass `--keep` to retain the generated payload for inspection.
