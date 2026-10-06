# Manuscript figure files

| File | Figure | Script and data |
| --- | --- | --- |
| `exp-example.pdf` | Figure 2 | `src/example.R` uses `data/example-curves.rds`. |
| `accuracy-k.pdf` | Figure 3 | `src/exp/exp-plotting.R` uses `data/results.rds`. |
| `runtime-k.pdf` | Figure 4 | `src/exp/exp-plotting.R` uses `data/results.rds`. |
| `accuracy-k-std.pdf` | Alternative Figure 3, not used in the manuscript | `src/exp/exp-plotting.R` uses `data/results.rds`. |
| `runtime-k-std.pdf` | Alternative Figure 4, not used in the manuscript | `src/exp/exp-plotting.R` uses `data/results.rds`. |
| `bc-covid.pdf` | Figure 5 | `src/data-covid19.R` downloads the Health Infobase COVID-19 CSV. |
| `can-temp-grid-kf.png` | Figure 6 | `src/data-cantemp-grid_kf.R` uses `data/world_temperatures.rda`. |
| `prop_success.pdf` | Figure 7 | `src/exp/exp-plotting.R` uses `data/results.rds`. |

Figure 1 is drawn directly with TikZ in `doc/admm.tex` and therefore has no
corresponding file in this directory.
