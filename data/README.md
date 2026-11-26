# Data

The input files are not committed to this repository (see `.gitignore`):

| File | Source |
| --- | --- |
| `prices_factors.csv` | Monthly adjusted close prices from Yahoo Finance for MKTX, FCX, TSM, JNJ and the S&P 500 (^GSPC), merged by month with the Fama-French five factors and the risk-free rate (all factors in percent). |
| `F-F_Research_Data_5_Factors_2x3.csv` | Raw factor file from the [Kenneth R. French Data Library](https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html). |

Recreate both with:

```bash
Rscript R/01_build_dataset.R
```

Yahoo Finance revises adjusted prices and the French library is updated monthly, so a fresh download can move estimates in the third decimal place.
