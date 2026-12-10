# Step 9: Table 1 (GridSample parameters, values typed in the script).
# Reads nothing. Writes: Manuscript/Tables/table1_grid_sample.tex; the municipality and
# lot list, not in the paper, goes to Data/processed/unused/municiplots.tex.
# Paper: Table 1.

# Municip summary --------------------------------------------------------------

municiplots <- tibble::tribble(
                 ~Lot, ~Enumeration, ~Province,       ~Municipality,
                    1,   "Minergy",         1,          "Aamchwok",
                    1,   "Minergy",         1,        "Hatuwagadi",
                    1,   "Minergy",         1,      "Udayapurgadi",
                    2, "SquareOne",         1, "Haleshi Tuwachung",
                    2, "SquareOne",         1,   "Maanebhanjhyang",
                    2, "SquareOne",         1,         "Gaurigunj",
                    3, "SquareOne",         1,            "Jahada",
                    3, "SquareOne",         1,         "Miklajung",
                    4,   "Minergy",         7,        "Bithadchir",
                    4,   "Minergy",         7,          "Kedarseu",
                    4,   "Minergy",         7,       "Dogadakedar",
                    5, "SquareOne",         7,             "Chure",
                    5, "SquareOne",         7,        "Baddikedar",
                    5, "SquareOne",         7,        "Badimalika",
                    6,   "Minergy",         7,      "Shuklaphanta"
                 )


stargazer(municiplots, summary = F, rownames = F,  float = F,
          out = here("Data", "processed", "unused", "municiplots.tex"))

gridsample <- tibble::tribble(
                                              ~Variable,                                              ~Input,
                                         "Sample Size:",                                               "400",
                              "Households per cluster:",  "10, representing a cluster size of 10 households",
                                   "Pixel re-sampling:", "5, scaling 100mx100m WorldPop pixels to 500mx500m",
                "Minimum people per pixel (500mx500m):",                  "40, to exclude uninhabited areas",
                            "Spatial Resampling Scale:",         "5; to ensure spatial distribution at 5km2"
                )

stargazer(gridsample, summary = F, rownames = F,  float = F,
          out = here("Manuscript", "Tables", "table1_grid_sample.tex"))
