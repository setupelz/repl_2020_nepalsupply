# zonal.stats(): drop-in replacement for spatialEco::zonal.stats() from spatialEco 1.3-2,
# which the 2020 code used. spatialEco 1.3-2 imports rgeos, which CRAN no longer
# distributes, and spatialEco 2.x removed the function. Same rule as 1.3-2: for each
# polygon, the statistic over every raster cell the polygon touches (unweighted, via
# exactextractr), with missing cells dropped. Returns a data frame with one column per
# statistic, as 1.3-2 did.
zonal.stats <- function(x, y, stats = c("min", "mean", "max")) {
  vals <- exactextractr::exact_extract(y, sf::st_as_sf(x), progress = FALSE)
  out <- lapply(stats, function(s) vapply(vals, function(d) match.fun(s)(d$value, na.rm = TRUE), numeric(1)))
  out <- as.data.frame(out)
  names(out) <- paste(stats, names(y), sep = ".")
  out
}
