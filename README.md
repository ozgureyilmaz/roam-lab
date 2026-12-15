# Roam Lab

[Open the R Shiny demo](https://ozgureyilmaz.github.io/roam-lab/)

Compare ten fictional eSIM plans in Turkish lira or explore a separate sample of 69 published offers in USD. The sample includes Japan, Europe and Global plans from five providers. Each offer links to a source in Market Intelligence. Review date: 15 December 2026. Prices and geographic coverage may change. The records are observations, not checkout quotes.

In Agent Lab, keep Japan, seven days, 8 GB of hotspot data and 900 TL. Toggle the publication of Kumo’s hotspot limit. The rule-based recommendation changes from Hikari to Kumo. No orders, activations, email or external model calls are made.

The first load downloads a browser R runtime. Run locally with R and the dependencies shiny, shinydashboard, DT, ggplot2, leaflet, jsonlite, htmltools and base64enc.

```r
shiny::runApp("app")
```

This repository contains only the runtime files. The project folder used in RStudio additionally contains the source workbook, data preparation code and tests. The interactive map uses [OpenStreetMap](https://www.openstreetmap.org/copyright) contributor data. Offline coastline from [Natural Earth](https://www.naturalearthdata.com/downloads/10m-physical-vectors/10m-land/).
