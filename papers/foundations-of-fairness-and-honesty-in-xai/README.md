# Foundations of fairness and honesty in XAI

Evidence for work done. It covers database records, screened titles and included studies.

| Folder | Holds |
|---|---|
| `config/` | Settings of this paper |
| `data/` | Web of Science and Scopus exports, screening decisions, manuscript tables, reading results |
| `results/` | Search, screening, studies, claims and the evidence matrix |
| `figures/` | Rebuilt charts and the study selection diagram, as SVG |
| `replication/` | Biblioshiny run log, record lists and screenshots |
| `supplementary/` | Supplement as Word and Excel; `tools/export_pdf.ps1` adds PDF copies |

Rebuild from the repository root with `Rscript run.R foundations-of-fairness-and-honesty-in-xai`.

## Limits

- certain records were dropped by biblioshiny's filter panel. See `results/screening/flow_counts.csv`.
- `results/evidence/evidence_matrix.csv` marks every item whose original coding could not be recovered.
