# Source code for manuscript figures

Run R scripts from the repository root so their relative `data/` and `fig/`
paths resolve correctly.

| Manuscript figure | Output | Source |
| --- | --- | --- |
| Figure 1 | Inline TikZ; no file in `fig/` | `doc/admm.tex` (`figure` environment labelled `fig:toy-tree`) |
| Figure 2 | `fig/exp-example-djm.pdf` | `src/example.R` |
| Figure 3 | `fig/accuracy-k.pdf` | `src/exp/exp-plotting.R` |
| Figure 4 | `fig/runtime-k.pdf` | `src/exp/exp-plotting.R` |
| Figure 5 | `fig/bc-covid.pdf` | `src/data-covid19.R` |
| Figure 6 | `fig/can-temp-grid-kf.png` | `src/data-cantemp-grid_kf.R` |
| Figure 7 | `fig/prop_success.pdf` | `src/exp/exp-plotting.R` |

## Experiment plotting code

- Figure 2 is generated from `data/example-curves.rds` by `src/example.R`.
- Figures 3 and 4 are generated from `data/results.rds` by
  `src/exp/exp-plotting.R`.
- No pre-existing Figure 7 generator was found in the repository. Its recovered
  `data/results.rds` plotting code is now in `src/exp/exp-plotting.R`.
