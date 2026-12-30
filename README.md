# Employee Utilisation Dashboard

Single-file Shiny dashboard for employee hours, study assignments, management summaries, interactive charts, Excel exports, and optional SMTP email alerts.

## Run locally

Install R, then install the packages used by `app.R`:

```r
install.packages(c(
  "shiny", "shinydashboard", "DT", "dplyr", "tidyr", "readr", "readxl",
  "writexl", "plotly", "ggplot2", "lubridate", "emayili", "scales", "htmltools"
))
shiny::runApp("path/to/employee-utilisation-dashboard")
```

The app opens on **Input Data**. Upload a CSV/XLS/XLSX workbook, or click **Load sample data** to explore the views.

## Input format

Long format is recommended for integrations:

```csv
Month,Manager,Project,Lead_Programmer,Programmer,Hours_Utilised
Nov,Vikrant K,Study 290001,Swatee L,Employee 001,30
Nov,Vikrant K,Study 290001,Swatee L,Employee 002,60
Dec,Vikrant K,Study 290001,Swatee L,Employee 001,40
```

The app also accepts wide month columns, including the screenshot layout with `Team member`, `Manager`, `Study`, `Name`, `SPL`, and month headings such as Nov, Dec, Jan. For this layout, `Team member` maps to Programmer, `Name` maps to Project, `Study` is retained as Study_Number, and `SPL` maps to Lead_Programmer. A two-row Excel header with month names above `Month`, `Month (+1)`, etc. is supported.

`Programmer` (or `Team member`) and `Manager` are required. `Project`/`Name`/`Study` and lead fields are optional; missing labels become `Unspecified`. Blank and non-numeric hour cells become zero. Repeated identical assignment keys are combined by summing hours.

## Utilisation definitions

Hours are summed across all filtered assignments for each programmer and month. The monthly target is 160 hours:

- **Under:** below 144 hours
- **Good:** 144 through 160 hours, inclusive
- **Over:** above 160 hours

Overview percentages count programmer-months. When several months are selected, employee bars show the average monthly hours per programmer. The heatmap shows monthly total hours by programmer.

## Email alerts

The alert page can export the selected alert list to Excel without SMTP setup. To send mail, configure these environment variables before starting R:

```text
SMTP_HOST=smtp.gmail.com
SMTP_PORT=587
SMTP_USERNAME=your.account@gmail.com
SMTP_PASSWORD=your-google-app-password
SMTP_FROM=your.account@gmail.com
```

For Gmail, use an app password for an account with two-step verification enabled. Store these values in your user `.Renviron` or deployment secret store, then restart R. Do not commit credentials to source control. The send button emails the currently selected alert table to the comma-separated recipients entered on the page.

## Package list

`shiny`, `shinydashboard`, `DT`, `dplyr`, `tidyr`, `readr`, `readxl`, `writexl`, `plotly`, `ggplot2`, `lubridate`, `emayili`, `scales`, `htmltools`.

## Limitations

This standalone example does not implement identity/role-based access control. Add your organization’s AD/SSO integration before exposing employee-level information broadly. The app treats each uploaded workbook as the current data snapshot; database/API connectors can replace `read_workbook()` later.
