# Helpers sourced by Steps 1, 2, 5 and 8 (mutate_cond(), rm.outlier() and others).
# Reads and writes nothing.

# Add in mutate_cond function --------------------------------------------------
# This function is like dplyr::mutate but acts on rows satisfying the condition.
mutate_cond <- function(.data, condition, ..., envir = parent.frame()) {
  condition <- eval(substitute(condition), .data, envir)
  condition[is.na(condition)] = FALSE
  .data[condition, ] <- .data[condition, ] %>% mutate(...)
  .data
}

# Add in winsorisation function ------------------------------------------------
# This function caps outliers to the 99%tile
rm.outlier <- function (dataset, var) {
  qnt99 <- quantile(dataset[[var]], probs = c(0.99), na.rm = TRUE)
  dataset[[var]][dataset[[var]] > qnt99] <- qnt99
  return(dataset[[var]])
} 

# A helper function to select choices from a specific list ---------------------
select_listvars <- function(listname) {
  a <- choices %>%
    filter(list == listname) %>%
    dplyr::select(name,label) %>%
    as.vector()
  return(a)
}

# Add labeler custom function to assign variables correct levels ---------------
labeler <- function(dataset, var, list) {
  return(set_labels(as.character(dataset[[var]]),
                    labels = (setNames(as.character(select_listvars(list)$label), select_listvars(list)$name))))
}

# Add in geom_split_violin function --------------------------------------------
# https://stackoverflow.com/questions/35717353/split-violin-plot-with-ggplot2

GeomSplitViolin <- ggproto("GeomSplitViolin", GeomViolin, 
                           draw_group = function(self, data, ..., draw_quantiles = NULL) {
                             data <- transform(data, xminv = x - violinwidth * (x - xmin), xmaxv = x + violinwidth * (xmax - x))
                             grp <- data[1, "group"]
                             newdata <- plyr::arrange(transform(data, x = if (grp %% 2 == 1) xminv else xmaxv), if (grp %% 2 == 1) y else -y)
                             newdata <- rbind(newdata[1, ], newdata, newdata[nrow(newdata), ], newdata[1, ])
                             newdata[c(1, nrow(newdata) - 1, nrow(newdata)), "x"] <- round(newdata[1, "x"])
                             
                             if (length(draw_quantiles) > 0 & !scales::zero_range(range(data$y))) {
                               stopifnot(all(draw_quantiles >= 0), all(draw_quantiles <=
                                                                         1))
                               quantiles <- ggplot2:::create_quantile_segment_frame(data, draw_quantiles)
                               aesthetics <- data[rep(1, nrow(quantiles)), setdiff(names(data), c("x", "y")), drop = FALSE]
                               aesthetics$alpha <- rep(1, nrow(quantiles))
                               both <- cbind(quantiles, aesthetics)
                               quantile_grob <- GeomPath$draw_panel(both, ...)
                               ggplot2:::ggname("geom_split_violin", grid::grobTree(GeomPolygon$draw_panel(newdata, ...), quantile_grob))
                             }
                             else {
                               ggplot2:::ggname("geom_split_violin", GeomPolygon$draw_panel(newdata, ...))
                             }
                           })

geom_split_violin <- function(mapping = NULL, data = NULL, stat = "ydensity", position = "identity", ..., 
                              draw_quantiles = NULL, trim = TRUE, scale = "area", na.rm = FALSE, 
                              show.legend = NA, inherit.aes = TRUE) {
  layer(data = data, mapping = mapping, stat = stat, geom = GeomSplitViolin, 
        position = position, show.legend = show.legend, inherit.aes = inherit.aes, 
        params = list(trim = trim, scale = scale, draw_quantiles = draw_quantiles, na.rm = na.rm, ...))
}

# Calculate mode

calculate_mode <- function(x) {
  uniqx <- unique(x)
  uniqx[which.max(tabulate(match(x, uniqx)))]
}

# Calculate standard error

std <- function(x, na.rm=FALSE) {
  if (na.rm) x <- na.omit(x)
  sqrt(var(x)/length(x))
}

# Boxplot median

box_med <- function(x){
  return(data.frame(y = median(x), label = round(median(x))))
}

box_med_perc <- function(x){
  return(data.frame(y = median(x), label = scales::percent(median(x), accuracy = 1)))
}
