# Quantitative Bias Analysis for Survey Mode Effects

Code and walkthrough accompanying:

> Wright, L., Tomova, G. D., Pina-Sánchez, J., & Silverwood, R. J. (2026). *Quantitative Bias Analysis for Survey Mode Effects: A Tutorial*. SocArXiv. https://doi.org/10.31235/osf.io/e4z7n_v1

- **Paper (preprint):** https://doi.org/10.31235/osf.io/e4z7n_v1
- **Walkthrough:** https://ljwright.github.io/qba-mode-effects/

## About

Surveys are increasingly performed using mixed-mode designs. Responses to survey items can vary systematically between modes due to differences in how items are presented (so-called *mode effects*), which can generate bias in analyses of mixed-mode survey data. Accounting for the bias from mode effects is not straightforward as observed differences between modes can also reflect differences in who is responding in each (so-called *mode selection*). 

The paper shows how to use **quantitative bias analysis (QBA)** to draw on existing evidence about the size of mode effects to assess or correct for bias from mode effects. It covers three methods:

- **Counterfactual simulation**: simulating what the data would have looked like had everyone responded in a single mode;
- **Misclassification simulation extrapolation (MC-SIMEX)**: adding further misclassification to a binary variable and extrapolating back to a situation with none;
- **Simple sensitivity analysis**: closed-form bounds ([VanderWeele & Li, 2019](https://doi.org/10.1093/aje/kwz133)) showing how large a mode effect would need to be to explain a result, which can be applied to published results.

The walkthrough contained in this repository (rendered [here](https://ljwright.github.io/qba-mode-effects/)) gives annotated `R` code for each method, using worked examples from the National Child Development Study (NCDS) and Next Steps. It is designed to be adapted for your own real-world analyses.

## Repository contents

| File / folder | Description |
|---|---|
| `walkthrough.qmd` | Quarto source for the walkthrough. Run this in RStudio to reproduce the analyses. |
| `walkthrough.html`, `walkthrough_files/` | Rendered walkthrough (also served at the link above). |
| `01_data_cleaning.R` | Creates the cleaned analysis datasets (`ncds.Rds`, `next_steps.Rds`) from the raw UK Data Service files. |
| `02_paper_items.R` | Produces the worked examples, figures and estimates reported in the paper. |
| `images/` | Figures used in the walkthrough and the paper. |
| `packages.bib`, `title-block.html` | Bibliography for R packages and the walkthrough title template. |
| `Mode Effects QBA Walkthrough.Rproj` | RStudio project file (sets the working directory). |
| `MANIFEST.txt` | File-by-file description, including how to recreate the data. |
| `index.html`, `.nojekyll` | Used by GitHub Pages to serve the walkthrough. |

## Reproducing the analyses

### 1. Get the data

The data cannot be redistributed, so they are not included here. Register with the [UK Data Service](https://ukdataservice.ac.uk/) and download:

- National Child Development Study: Age 50, Sweep 8, 2008–2009 (SN 6137). https://doi.org/10.5255/UKDA-SN-6137-2
- National Child Development Study: Age 55, Sweep 9, 2013 (SN 7669). https://doi.org/10.5255/UKDA-SN-7669-1
- Next Steps: Sweeps 1–9, 2004–2023 (SN 5545). https://doi.org/10.5255/UKDA-SN-5545-11

### 2. Point R to the data

Create a file called `.Renviron` in this folder with the locations of the downloaded Stata files, for example:

```
ncds_fld=C:/Data/NCDS
ns_fld=C:/Data/Next Steps
```

`ncds_fld` should contain `50y/ncds_2008_followup.dta` and `55y/ncds_2013_flatfile.dta`; `ns_fld` should contain `ns8_2015_main_interview.dta`. Restart R after creating the file. (`.Renviron` is excluded from version control.)

### 3. Run the code

1. Open `Mode Effects QBA Walkthrough.Rproj` in RStudio.
2. Install the required packages:
   ```r
   install.packages(c("tidyverse", "haven", "labelled", "glue", "janitor",
                      "broom", "skimr", "expm", "MASS", "AER"))
   ```
3. Run `01_data_cleaning.R` to create `ncds.Rds` and `next_steps.Rds`.
4. Render `walkthrough.qmd` (requires [Quarto](https://quarto.org/)), or run `02_paper_items.R` to reproduce the results in the main manuscript.

The walkthrough was rendered with R 4.5.2 and Quarto 1.8.27; full package versions are listed by `sessionInfo()` at the end of the walkthrough.

## Citation

If you use this code or the methods described, please cite the paper:

```
Wright, L., Tomova, G. D., Pina-Sánchez, J., & Silverwood, R. J. (2026). Quantitative Bias Analysis for Survey Mode Effects: A Tutorial. SocArXiv. https://doi.org/10.31235/osf.io/e4z7n_v1
```

## Acknowledgements

We thank the cohort members of the National Child Development Study and Next Steps for their time. This work was funded as part of [Survey Futures](https://surveyfutures.net/), a project funded by the Economic and Social Research Council (ES/X014150/1). The UCL Centre for Longitudinal Studies is supported by the Economic and Social Research Council (ES/W013142/1). Neither CLS nor the UK Data Service bears any responsibility for the analysis or interpretation of these data.

## Licence

This repository is released under the [MIT Licence](LICENSE). You are free to use, adapt and share the code, provided the copyright notice is kept. Please also cite the paper if you use the methods.

## Contact

Liam Wright, Centre for Longitudinal Studies, University College London: liam.wright@ucl.ac.uk. Questions and suggestions are welcome via [GitHub issues](https://github.com/ljwright/qba-mode-effects/issues).
