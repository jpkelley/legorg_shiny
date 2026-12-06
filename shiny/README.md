# LEGOrg Evolution

## Start the app

Unzip the download. In R or RStudio, install the packages once.

```r
install.packages(c("shiny", "ggplot2", "googlesheets4", "httr", "readxl"))
```

Open the extracted folder as your working directory, then run:

```r
shiny::runApp(launch.browser = TRUE)
```

The app opens in **Demo** mode. Class 1 and Class 2 have different numbers of tables so you can test the selector without connecting to Google. You can also switch to **Excel snapshot** and load a saved workbook independently for each class. That mode reads the uploaded copy once and shows its saved measurements.

## Connect the two live class workbooks

Run this in the same R session before starting Shiny. Use the Google account with access to both workbooks.

```r
googlesheets4::gs4_auth(
  scopes = "https://www.googleapis.com/auth/spreadsheets.readonly"
)
shiny::runApp(launch.browser = TRUE)
```

1. Select **Google Sheets** and **Class 1**, then paste its workbook URL into the sidebar.
2. Switch to **Class 2** and paste the other workbook URL. Both inputs are retained while the app is open.
3. Choose the class you want to project. The app discovers that workbook’s `table_01`, `table_02`, etc. tabs. Click **Refresh now** after adding or renaming tabs.
4. Test before class by entering five distances and checking that the plot updates. Clear the test measurements before students begin.

To prefill the URLs each time, set `LEGORG_CLASS_1_SHEET` and `LEGORG_CLASS_2_SHEET` with `Sys.setenv()` before launching. The app reads the workbook with your existing Google permissions. It does not edit or share it. Run the app locally for projection.

## Workbook and plot conventions

- Use the colored LEGOrg workbook layout. The app reads the five median distances starting at H10, H29, H48, H67 and H86. Each table tab can have up to five generations. Change `first_rows` in `app.R` if the build rows move.
- The app classifies each table using Position 1 in Generation 1. All pink is **Pink-only**, all blue is **Blue-only**, multiple colors is **Mixed**, and any other constant color is **Other fixed**. Missing starting colors are **Unclassified**.
- An online refresh requests the active class's data in one batch every 15 seconds. A failed refresh retains that class's last successful data. A blank or invalid distance is missing. A measured zero counts toward completing a generation.
- Smooth curves use positive distances and a common bandwidth. Percentages at zero and table counts are listed above each panel. A group needs at least five positive observations and two distinct distances for a curve. Rug marks show the positive distances when data are sparse. The x-axis has a user-set minimum span and expands if a measured distance exceeds it.
- The optional matched-table setting affects the density view and its PNG download. Summary and distance CSVs always report the selected class's available data. The distance CSV preserves unfinished generations and identifies them in the `complete` column.
