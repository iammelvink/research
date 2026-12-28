# Evidence for work done

Each folder in `papers/` holds the data, evidence and results of one review. The code in `R/` is shared and finds the papers by itself.

[![Code License](https://img.shields.io/badge/Code%20License-GPLv2-blue.svg)](https://www.gnu.org/licenses/old-licenses/gpl-2.0.en.html)
[![LinkedIn](https://img.shields.io/badge/LinkedIn-Follow%20%40iammelvink-blue.svg?style=social&logo=linkedin)](https://www.linkedin.com/in/iammelvink)


## Rebuild

Needs R 4.5.1, with `Rscript` on PATH, and the database exports in each `data/exports/`. Git ignores those files, so a clone does not contain them.

```sh
Rscript -e "install.packages('renv', repos = 'https://cloud.r-project.org')"
Rscript -e "renv::restore(prompt = FALSE)"
Rscript run.R                  # every paper in papers/
Rscript run.R <paper folder>   # one paper
Rscript tests/run.R
```

## Add or remove a paper

Delete its folder, or add one. No code changes.

A new paper needs:

| File | Holds |
|---|---|
| `config/paper.yml` | `title`, `years` and the counts the manuscript reports |
| `data/exports/` | `wos_<year>.txt.xz` and `scopus_<year>.csv.xz` for each search round, one or more |
| `data/rayyan/`, `data/fulltext/`, `data/zotero/` | Screening decisions and the reference list |
| `data/manuscript/` | `text.csv` and `references.csv` |

Everything else is optional and is used when present:

| File | Adds |
|---|---|
| `study_table` in `paper.yml` | Checks the manuscript's study table; the number is the table's position in the Word file |
| `config/claims.yml`, `config/coding.yml`, `config/items.yml` | Links from tables, themes and figures to studies |
| `config/links.yml`, `config/reasons.yml` | Title differences between sources, and reasons no file records |
| `config/charts.R` | The paper's own charts; without it, one chart of studies per year is drawn |

## Steps that need other material

| Step | Command | Needs |
|---|---|---|
| Fill `data/` | `Rscript R/ingest.R <research folder> <Zotero folder> [paper ...]` | Original files and `config/source.yml`, which is not shared |
| Biblioshiny replication | `Rscript R/biblioshiny_run.R <paper folder>` | A Chromium browser; set `CHROMOTE_CHROME` if it is not found |
| Page text of PDFs | `Rscript R/pdf_index.R <Zotero folder> <cache folder>` | Zotero PDFs |
| Appraisal and passages | `Rscript R/read_pdfs.R <cache folder> <paper folder>` | Page text |
| PDF copies of supplements | `powershell -File tools/export_pdf.ps1` | Microsoft Word on Windows |

## Formats

Charts and diagrams are SVG. Word files hold editable shapes, charts and tables. Screenshots are lossless WebP. Database exports are XZ files, which R reads directly.

## Evidence types

- A: code rebuilds the item from source records.
- B: an original file records it.

## Data and privacy

E-mail addresses are removed and reviewers appear as codes. The exports come from Web of Science and Scopus and stay subject to their terms.
