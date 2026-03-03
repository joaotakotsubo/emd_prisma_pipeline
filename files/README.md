# Input files (database exports)

This pipeline expects *raw export files* to be placed in this folder **with the exact filenames below**:

- `embase_core.txt`
- `pubmed_core.txt`
- `pubmed_multi.txt`
- `pubmed_pattern.txt`
- `wos_core.txt`
- `scopus_core.txt`
- `scielo_pt.csv`
- `scielo_es.csv`
- `snowballing/snowball_raw.csv`

## Important (licensing / redistribution)
Some sources are subscription databases (e.g., Embase, Scopus, Web of Science).  
**Do not publish/redistribute** their raw exports unless you have explicit permission under your institutional license.

Recommended approach for an open GitHub repository:
- keep this folder empty (except README / .gitkeep)
- document the exact search strategies (see `docs/`)
- allow readers with access to those databases to re-run the search and place the exports here locally.
