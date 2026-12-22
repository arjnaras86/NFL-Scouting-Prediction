# NFL Scouting Prediction

This R project tests whether speed gained through a Combine slant break improves forecasts of rookie NFL receiver separation beyond 40-yard dash time and weight. It uses the supplied 2027 NFL Big Data Bowl Combine tracking and regular-season play data.

On the 19 receivers in the held-out 2025 class, adding slant speed gain raised mean absolute error from **0.171 to 0.190**. The paired 95% bootstrap interval for the change in error was **−0.004 to +0.046**. The baseline also had lower error in all four sensitivity checks. The result applies to this drill metric and this measure of rookie separation.

The [editable Word report](NFL%20Big%20Data%20Bowl%20Report.docx) describes how the metric was built, shows actual drill traces, and discusses the implications for scouting.

## Project structure

| Path | Contents |
|---|---|
| [run_analysis.R](run_analysis.R) | Base R script for cleaning, feature extraction, model fitting, validation, and plotting |
| [data/](data/README.md) | Local competition CSVs and instructions for reproducing the data layout |
| [results/](results/) | Generated figures, model summaries, predictions, and diagnostic tables |
| [NFL Big Data Bowl Report.docx](NFL%20Big%20Data%20Bowl%20Report.docx) | Editable Word report |
| [NFL Scouting Prediction.Rproj](NFL%20Scouting%20Prediction.Rproj) | RStudio project file |
| [Run analysis.cmd](Run%20analysis.cmd) | Windows launcher |
| [renv.lock](renv.lock) | Recorded R environment and renv version |

## Reproduce the analysis

1. Obtain the CSVs from the competition and place them directly in data/. The script needs combine_results.csv, combine_tracking.csv, games.csv, player_play.csv, and players.csv. The raw competition CSVs and archives are ignored by Git. See the [data setup instructions](data/README.md).
2. Open a terminal in the project folder and run the following command with Rscript on your PATH.

```powershell
Rscript --vanilla run_analysis.R
```

In Positron, you can also open the project folder, open run_analysis.R, and click **Source**. On Windows, double-click Run analysis.cmd if you prefer the launcher. The analysis itself uses base R. The project’s .Rprofile activates renv in an ordinary R session, while the terminal command above skips startup profiles.

The script writes to results/ and replaces its generated files on a rerun. To read the CSVs from another directory, pass the directory path as the first argument.

## Analysis design

- **Combine feature.** Use the 10 Hz left-slant traces to estimate the turn and measure the change in smoothed speed over the next half-second. Aggregate usable attempts to one value per receiver.
- **NFL outcome.** Average rookie regular-season separation at pass release relative to the expected value for the route and coverage. Learn those expectations from the development classes.
- **Model comparison.** Fit two linear models on 45 receivers from the 2023 and 2024 draft classes. The baseline uses 40 time and weight. The second adds slant speed gain. Compare the predictions for the same 19 eligible receivers in 2025.

## Start with these results

- [Drill paths and speed traces](results/01_break_examples.png) show how the feature is measured.
- [Cohort counts](results/cohort_counts.csv) show how many receivers qualified at each stage.
- [Held-out error chart](results/03_heldout_error.png) and [model metrics](results/holdout_metrics.csv) show how both models performed in 2025.
- [Paired MAE comparison](results/mae_improvement.csv) reports baseline MAE minus tracking-model MAE. Positive values favor the tracking model.
- [Sensitivity checks](results/sensitivity_metrics.csv) show how alternative route minimums, raw separation, and a 2024 holdout affected the comparison.

A local rerun also generates attempt-level diagnostics, player-level predictions, scouting cards, and R session information.
