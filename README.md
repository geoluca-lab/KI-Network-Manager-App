Here the link to the app
https://geoluca-lab.shinyapps.io/KI-network-manager-app/


# KI Network Manager App

A Shiny application to manage, update, explore, map, and export Key Informant databases.

## Main features
- Import existing KI database
- Update database with new KI data
- Harmonise non-standard datasets
- Track KI engagement history
- Generate recontact lists
- Explore KI records by admin area and sector
- Map KI locations and referral links
- Export protected outputs
- Upload filtered database to Kobo as a media file

## How to run

```r
install.packages("renv")
renv::restore()
shiny::runApp()
