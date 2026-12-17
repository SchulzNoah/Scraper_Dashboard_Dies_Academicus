## Scraping and Visualizing the Best Graduates (University of Duisburg-Essen)

This repository contains an R script that scrapes the best graduates of the University of Duisburg-Essen (winners of the *Dies Academicus*) between 2013 and 2025 from the University website (https://www.uni-due.de/de/absolventenehrung/fak2025.php) and visualizes the results in a Shiny dashboard. The Shiny dashboard is hosted and can be viewed [here](https://schulznoah.shinyapps.io/best_graduates_uni_due/).

<img width="2533" height="1340" alt="grafik" src="https://github.com/user-attachments/assets/abf2ae15-5bb6-4068-ab8f-267c9552f3d4" />


### Gender classification

First names are classified offline with `data/vornamen_gender.csv` (~39,000 first names, German usage takes precedence). It is derived from `nam_dict.txt` by Jörg Michael, licensed under the GNU Free Documentation License 1.2; it can be rebuilt with `tools/build_name_dictionary.py`. Only names not found there are sent to [genderize.io](https://genderize.io) (free tier: 100 names/day, cached in `data/genderize_cache.csv`). Remaining unknown names are reported on startup and can be added to `MANUELLE_KORREKTUREN` in the script.

### Deployment (shinyapps.io)

```r
# in the app folder: Scraper_and_Dashboard.R renamed to app.R, plus data/
rsconnect::deployApp(appFiles = c("app.R", "data/vornamen_gender.csv", "data/genderize_cache.csv"),
                     appName = "best_graduates_uni_due")
```
