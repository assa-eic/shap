# SHAP Endline Survey Progress Dashboard

An R Shiny dashboard built from the summary tables in **Progress2026.pdf**. It displays survey completion by ADD, district, EPA and enumerator, plus data-quality checks.

## Main features

- Overall target, completed and outstanding interviews
- Progress charts and searchable tables by ADD and district
- EPA filters for ADD, district and scheme
- Enumerator performance ranking
- Downloadable EPA table through the DataTables buttons
- Empty data-quality tables ready for future wrong-age and wrong-household-size records

## Run locally

1. Install R and RStudio.
2. Open this folder as an RStudio project or set it as your working directory.
3. Install packages:

```r
source("install_packages.R")
```

4. Run the application:

```r
shiny::runApp()
```

## Put the code on GitHub

Create an empty GitHub repository, then from this folder run:

```bash
git init
git add .
git commit -m "Initial SHAP progress dashboard"
git branch -M main
git remote add origin https://github.com/YOUR-USERNAME/YOUR-REPOSITORY.git
git push -u origin main
```

## Deployment note

A standard R Shiny application cannot run directly on ordinary GitHub Pages because it needs an R server. GitHub can host the source code, while the live dashboard is deployed to one of these services:

### shinyapps.io

```r
install.packages("rsconnect")
rsconnect::setAccountInfo(
  name = "YOUR-ACCOUNT",
  token = "YOUR-TOKEN",
  secret = "YOUR-SECRET"
)
rsconnect::deployApp()
```

### Posit Connect or Shiny Server

Push the repository to GitHub and connect the repository from your server's deployment interface.

## Updating the dashboard

Replace or edit the CSV files inside the `data/` folder. Keep the existing column names so the app continues to work.

## Source

SHAP Endline Survey progress summary, July 2026; last compiled 30 July 2026.
