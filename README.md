# Nonparametric inference in R and SPSS

**R · SPSS · Repeated measures**  |  Dots show the median and bars span the middle 50% of observations. The same 31 participants contributed to all three periods.

![Medians of 6, 5 and 4 events per two weeks. Interquartile ranges overlap.](results.png)

Eight research questions across three study designs. [Full Turkish report](report.pdf) · [31 SPSS tables with bookmarks](SPSS-tables.pdf) · [R figures and console output by group](R-outputs.zip)

| Questions | Data and design | Original source | SPSS tables |
|---|---|---|---|
| 1, 3, 4, 6 | 911 observations from survival::colon, independent groups | [Group 1](Grup1_R.R) | 01–05, 09–16, 22–24 |
| 2, 5, 7 | 31 participants from MASS::epil, repeated measures | [Group 2](Grup2_R.R) | 06–08, 17–21, 25–27 |
| 8 | 72 monthly observations from MASS::deaths | [Group 3](Grup3_R.R) | 28–31 |

## What changed with the design?

For independent groups I used rank comparisons. For repeated measurements I matched each participant across periods and converted eight baseline weeks to a two-week rate. The Friedman test found evidence of a difference across periods (χ² = 9.42, p = 0.009). A within-group change cannot establish a treatment effect. The monthly trend estimate (Kendall τ ≈ −0.207) needs a separate seasonality and autocorrelation check.

## Run the original coursework
Start R in the repository root. Install the packages once and generate the three SAV files from the distributed R datasets. Then open each group script in RStudio and run it in its own session to inspect plots and results.

```r
install.packages(c("survival","MASS","haven","dplyr","fBasics","DescTools","BSDA","ggplot2","tidyr","e1071","trend"))
source("Veri-alma.R", encoding="UTF-8")
```

The original four R files are the primary source. The additional analysis.R is an AI-assisted condensed reproduction, not the original analysis. R execution has not been reverified in this environment. The report and tables are preserved outputs. The SAV inputs are regenerated locally. SPSS viewer files and duplicate office exports are omitted.
