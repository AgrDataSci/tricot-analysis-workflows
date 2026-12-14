# Papers about this repository

Two papers describe these workflows. Both point to the repository as the home of the current version.

| File | Holds |
|---|---|
| `paper.Rmd`, `paper.bib`, `elsarticle.cls` | A short software paper, rendered to `paper.pdf` by the GitHub Action `render-paper.yml` at each change |
| `report.yml` | Title, authors, logos, citation, acknowledgements and the AI statement of the working paper |
| `content/report.md` | The text of the working paper |
| `script/pilot-groundnut.py` | Draws the figures of the groundnut pilot and checks its numbers against the R reference of the use case |
| `output/` | The working paper as PDF for CGSpace, as Word for comments, its machine-readable summary, the pilot figures with their data, and the reference check |
| `maniva-logo.svg` | The maniva logo shown in the README |

## Working paper for CGSpace

The working paper reports Deliverable 4 of the CGIAR Digital Transformation Accelerator package AI Phenotyping Recommender for Late-Stage Breeding (Alliance_DTA_02PhenoRecommender), ABC 14. It follows the working paper type of [maniva-reports](https://github.com/AgrDataSci/maniva-reports) with the cgiar-dta theme, as the environment-data paper does.

The pilot runs the Python translation of `use-cases/does-this-variety-fit-the-product-profile` with the ports pinned in `requirements-python.txt` and `requirements-pygosset.txt`. Run the use case first, then `python3 docs/script/pilot-groundnut.py` from the root of this repository, as the script's header says.

Render it from the root of this repository with a clone of maniva-reports beside it.

```bash
MANIVA_REPORTS=../maniva-reports python3 ../maniva-reports/script/render.py docs
MANIVA_REPORTS=../maniva-reports python3 ../maniva-reports/tests/check-report.py docs
```

The renderer needs the Python packages markdown and pyyaml, Google Chrome or Chromium for the PDF and pandoc for the Word file. Rendering from a folder outside maniva-reports needs its `claude-kauedesousa` branch until that branch is merged.

## Status

Draft for review by the authors. The counts in the text come from the files of this repository on 14 December 2026. The pilot ran on the same day, and its analysis level is python-checked, with 1,601 of 1,601 reference values matching R in `output/tables/reference-check.csv`. The Zenodo DOIs of the four Python ports are placeholders in the references until their first releases. After the first GitHub release, add the Zenodo concept DOI to the citation in `report.yml` and to the reference of the repository in `content/report.md`. Set `approved: true` in `report.yml` once the authors approve the text, render again and deposit the PDF on CGSpace. Put the CGSpace handle in `colophon.handle` when CGSpace issues it.
