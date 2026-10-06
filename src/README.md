# Source code for manuscript figures

Run R scripts from the repository root so their relative `data/` and `fig/`
paths resolve correctly.

| Figure | Script | Data | Output |
| --- | --- | --- | --- |
| Figure 1 | `doc/admm.tex` | Inline TikZ; no external data. | No file in `fig/`. |
| Figure 2 | `src/example.R` | `data/example-curves.rds` | `fig/exp-example.pdf` |
| Figures 3, 4, and 7 | `src/exp/exp-plotting.R` | `data/results.rds` | `fig/accuracy-k.pdf`, `fig/runtime-k.pdf`, and `fig/prop_success.pdf` |
| Alternative Figures 3 and 4 | `src/exp/exp-plotting.R` | `data/results.rds` | `fig/accuracy-k-std.pdf` and `fig/runtime-k-std.pdf` |
| Figure 5 | `src/data-covid19.R` | Health Infobase COVID-19 CSV downloaded at run time. | `fig/bc-covid.pdf` |
| Figure 6 | `src/data-cantemp-grid_kf.R` | `data/world_temperatures.rda` | `fig/can-temp-grid-kf.png` |
