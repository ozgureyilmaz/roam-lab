# Only the published hotspot field changes. Price and actual capacity stay fixed.
publish <- function(catalog, complete) {
  if (!complete) catalog$share[catalog$id == "JP2"] <- NA
  catalog
}

# Global plans cover both Japan and Europe for the full plan period.
evaluate <- function(catalog, region, days, need, budget) {
  d <- catalog[catalog$region %in% c(region, "Global"), ]
  d <- d[order(d$price, d$id), ]
  d$reason <- "Eligible"
  for (i in seq_len(nrow(d))) {
    if (d$days[i] < days)         d$reason[i] <- "Too short"
    else if (d$price[i] > budget) d$reason[i] <- "Over budget"
    else if (d$gb[i] < need)      d$reason[i] <- "Too little data"
    else if (is.na(d$share[i]))   d$reason[i] <- "Needs confirmation"
    else if (d$share[i] < need)    d$reason[i] <- "Hotspot too low"
  }
  # The first eligible plan in price order is the cheapest verified match.
  ok <- which(d$reason == "Eligible")
  if (length(ok)) d$reason[ok[1]] <- "Recommended"
  d
}
