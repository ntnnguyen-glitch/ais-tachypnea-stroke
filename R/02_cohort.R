# Landmark cohort at ICU hour 12 and analysis variables.
# Exposure x: share of hours with SpO2 >= 94% and a recorded respiratory rate in which the
# hourly median respiratory rate was >= 22/min, expressed per 25 percentage points (x = 4 * share).

build_cohort <- function(ex) {
  total <- ex$features
  stopifnot(!anyDuplicated(total$id))
  total <- total[order(total$id), ]
  for (v in c("death", "died_unit", "male", "air", "broad_air", "limit_care")) total[[v]] <- as.integer(total[[v]])
  total$o2doc <- ifelse(is.na(total$o2doc), 0L, as.integer(total$o2doc))
  total$o2high <- as.integer(total$o2high)
  hist <- ex$history
  total <- merge(total, hist, by = "id", all.x = TRUE, sort = TRUE)
  for (v in c("copd", "hf", "af", "dm")) total[[v]] <- ifelse(is.na(total[[v]]), 0L, as.integer(total[[v]]))

  at12 <- with(total, !is.na(los) & !is.na(hlos) & los > 12 & hlos > 12 & (death == 0 | (!is.na(dt) & dt > 12)))
  alive <- total[at12, ]
  d <- alive[alive$n >= 4, ]
  stopifnot(all(d$x >= 0 & d$x <= 4), all(d$n >= 4 & d$n <= 12))

  d$age10 <- d$age / 10
  d$missing_motor <- as.integer(is.na(d$gcs))
  d$motor <- ifelse(is.na(d$gcs), 6, d$gcs)
  d$death7 <- as.integer(d$death == 1 & !is.na(d$dt) & d$dt <= 180)
  d$unitdeath <- as.integer(d$died_unit)
  d$group <- factor(ifelse(d$x == 0, "0%", ifelse(d$x <= 1, ">0-25%", ">25%")),
                    levels = c("0%", ">0-25%", ">25%"))
  d$middle <- as.integer(d$group == ">0-25%")
  d$upper <- as.integer(d$group == ">25%")
  d$hinge <- pmax(d$x - 1, 0)
  d$interaction <- d$x * d$air
  d$share <- 25 * d$x
  d$apache10 <- d$apache / 10
  d$broad_interaction <- d$x * d$broad_air

  died12 <- with(total, !at12 & death == 1 & !is.na(dt) & dt <= 12)
  flow <- list(icu_stays = ex$icu_stays, index = nrow(total), at12 = nrow(alive), analysed = nrow(d),
               not_at12 = nrow(total) - nrow(alive), died_by12 = sum(died12),
               few_hours = nrow(alive) - nrow(d), sites = length(unique(d$site)),
               groups = as.list(table(d$group)))
  list(data = d, flow = flow)
}
