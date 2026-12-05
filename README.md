# Graduate employment dashboard

An R Shiny dashboard of a survey of Eduvos IT graduates. It shows which
programming languages, databases, web frameworks and cloud platforms graduates
use, and the employment rate by study field. Built for my BSc Information Technology (Data Science) at
Eduvos (2025).

![Dashboard home](https://i.imgur.com/QA72jZe.png)

## What it shows

- The most used programming languages, databases, web frameworks and cloud platforms.
- Employment by study field: IT, computer science and data science.

## Data

`cleaned_graduate_survey.csv` is in this repo: about 10,800 survey responses
and 13 columns, from campus and study field to tools used and employment status.
`DataCleaning.R` produced it from the raw `graduate_survey.csv`, which is not
included.

## Run it

In R:

```r
install.packages(c("shiny", "shinydashboard", "ggplot2", "dplyr", "tidyr", "DT"))
shiny::runGitHub("graduate-employment-dashboard", "M-Moshoeshoe")
```

Or clone the repo and run `shiny::runApp()` in its folder.

## Files

- `app.R`: the dashboard.
- `DataCleaning.R`: selects the 13 columns and cleans the raw survey.
- `data_visualization.R`: the same charts as static plots.

## Screenshots

Inside the dashboard:

![Dashboard view](https://i.imgur.com/zgMZK17.png)

Employment rate by study field:

![Employment rate](https://i.imgur.com/oY7LCfr.png)
