context("Scatter to diameter and carbon quota conversion")
library(popcycle)

source("helper.R")

INSTS <- c("740", "751", "989", "130")

# Build an OPP-like data frame whose normalized scatter (fsc_small / beads_fsc)
# equals s
opp_with_scatter <- function(s, beads_fsc = 1000) {
  data.frame(fsc_small = s * beads_fsc, pe = rep(1, length(s)), chl_small = rep(1, length(s)))
}

test_that("Polynomial calibration table covers all instruments", {
  calib <- read_scatter_calib_csv()
  expect_true(all(INSTS %in% calib$instrument))
  for (inst in INSTS) {
    for (variable in c("diameter", "Qc")) {
      for (quant in c("lwr", "mid", "upr")) {
        n <- sum(calib$instrument == inst & calib$variable == variable & calib$index == quant)
        expect_equal(n, 1)
      }
    }
  }
})

test_that("Polynomial conversion matches reference values", {
  # Reference values computed independently with R/apply_calibration.R in
  # https://github.com/seaflow-uw/seaflow-fsc-calibration (degree-3 polynomials).
  # 130 includes the interim field correction (lab polynomial at s / 1.891286;
  # s = 0.0005 is below its scatter_min and is clamped).
  s <- c(0.0005, 0.01, 0.1, 1, 5, 20)
  expected <- list(
    "740" = list(diam = c(0.3503917459, 0.6294696229, 1.138225259, 2.701711302, 6.244883811, 15.61401253),
                 Qc = c(0.009998349169, 0.04532462779, 0.2089527676, 1.94360401, 16.88232194, 179.5753798)),
    "751" = list(diam = c(0.2686629053, 0.5259107224, 1.0580045, 2.953352519, 7.9794011, 23.60239345),
                 Qc = c(0.005038893814, 0.02850574186, 0.1730442252, 2.445641339, 31.7733266, 521.4418941)),
    "989" = list(diam = c(0.2977282839, 0.5623410002, 1.090639355, 2.875149249, 7.327479595, 20.29174376),
                 Qc = c(0.006568030571, 0.03388275184, 0.1871529721, 2.282039402, 25.50129506, 353.0720149)),
    "130" = list(diam = c(0.3524752144, 0.5525190725, 0.9613414566, 2.135759927, 4.623739762, 10.77158898),
                 Qc = c(0.01015245487, 0.03237690193, 0.1351461612, 1.059801674, 7.774317085, 68.90665015))
  )
  for (inst in INSTS) {
    got <- size_carbon_conversion(opp_with_scatter(s), beads_fsc = 1000, inst = inst)
    expect_equal(got$diam_mid, expected[[inst]]$diam, tolerance = 1e-8)
    expect_equal(got$Qc_mid, expected[[inst]]$Qc, tolerance = 1e-8)
  }
})

test_that("Polynomial conversion adds the same columns as the legacy lookup", {
  got <- size_carbon_conversion(opp_with_scatter(c(0.01, 1)), beads_fsc = 1000, inst = "740")
  expect_equal(names(got), c("fsc_small", "pe", "chl_small",
                             "diam_lwr", "Qc_lwr", "diam_mid", "Qc_mid", "diam_upr", "Qc_upr"))
  # Tibble input is accepted
  got_tbl <- size_carbon_conversion(tibble::as_tibble(opp_with_scatter(c(0.01, 1))),
                                    beads_fsc = 1000, inst = "740")
  expect_equal(got_tbl$diam_mid, got$diam_mid)
  # Numeric instrument serial is accepted
  got_num <- size_carbon_conversion(opp_with_scatter(c(0.01, 1)), beads_fsc = 1000, inst = 740)
  expect_equal(got_num$diam_mid, got$diam_mid)
})

test_that("Diameters and Qc are ordered, monotonic and consistent", {
  s <- 10^seq(log10(0.0005), log10(20), length.out = 2000)
  for (inst in INSTS) {
    got <- size_carbon_conversion(opp_with_scatter(s), beads_fsc = 1000, inst = inst)
    # lower refractive index -> larger cells
    expect_true(all(got$diam_lwr <= got$diam_mid))
    expect_true(all(got$diam_mid <= got$diam_upr))
    # increasing inside the calibrated range, flat where clamped outside it
    calib <- read_scatter_calib_csv()
    rng <- calib[calib$instrument == inst & calib$variable == "diameter" & calib$index == "mid",
                 c("scatter_min", "scatter_max")]
    inside <- s >= rng$scatter_min & s <= rng$scatter_max
    expect_true(all(diff(got$diam_mid[inside]) > 0))
    expect_true(all(diff(got$diam_mid) >= 0))
    # Qc = 0.261 * V^0.860 (Menden-Deuer & Lessard 2000) applied to diameter
    for (quant in c("lwr", "mid", "upr")) {
      d <- got[[paste0("diam_", quant)]]
      expect_equal(got[[paste0("Qc_", quant)]], 0.261 * (pi / 6 * d^3)^0.860, tolerance = 1e-8)
    }
  }
})

test_that("Normalized scatter outside the calibrated range is clamped", {
  got <- size_carbon_conversion(opp_with_scatter(c(1e-6, 0.0005, 20, 1000)),
                                beads_fsc = 1000, inst = "751")
  expect_equal(got$diam_mid[1], got$diam_mid[2])
  expect_equal(got$diam_mid[4], got$diam_mid[3])
  expect_equal(got$Qc_upr[1], got$Qc_upr[2])
  expect_equal(got$Qc_upr[4], got$Qc_upr[3])
  # Zero scatter is clamped too, not -Inf
  got0 <- size_carbon_conversion(opp_with_scatter(0), beads_fsc = 1000, inst = "751")
  expect_equal(got0$diam_mid, got$diam_mid[2])
})

test_that("Missing values and empty input are handled", {
  got <- size_carbon_conversion(opp_with_scatter(c(NA, 1)), beads_fsc = 1000, inst = "740")
  expect_true(is.na(got$diam_mid[1]))
  expect_false(is.na(got$diam_mid[2]))
  got_empty <- size_carbon_conversion(opp_with_scatter(numeric(0)), beads_fsc = 1000, inst = "740")
  expect_equal(nrow(got_empty), 0)
  expect_true("Qc_upr" %in% names(got_empty))
})

test_that("Unknown instrument is an error", {
  expect_error(
    size_carbon_conversion(opp_with_scatter(1), beads_fsc = 1000, inst = "999"),
    "missing entry in scatter calibration table"
  )
})

test_that("Legacy Mie lookup table is still used when provided", {
  mie <- read_mie_csv("../testdata/calibrated-mie.de77773.2020-10-23.csv")
  s <- c(0.001, 0.05, 0.5, 2, 10)
  got <- size_carbon_conversion(opp_with_scatter(s), beads_fsc = 1000, inst = "740", mie = mie)
  id <- findInterval(s, mie$scatter, all.inside = TRUE)
  expect_equal(got$diam_mid, mie[id, "diam_740_mid"])
  expect_equal(got$Qc_lwr, mie[id, "Qc_740_lwr"])
})

test_that("Classify all files with the polynomial calibration", {
  x <- setUp()

  file.copy(x$db.full.one, file.path(x$tmp.dir, "test.db"))
  db <- file.path(x$tmp.dir, "test.db")
  reset_vct_table(db)
  gating_id <- "0e283d1c-ba99-4dca-99bb-35735eeafc48"
  # Gating plan (bead values and serial per file), built before classification
  # because the plan skips files already classified with this gating ID
  plan <- popcycle:::create_full_gating_plan(
    NULL, db, normalizePath(x$opp.one.input.dir), x$vct.output.dir,
    gating_id = gating_id
  )
  expect_true(nrow(plan) > 0)
  # No mie_table: default polynomial calibration
  classify_opp_files(db, x$opp.one.input.dir, NULL, x$vct.output.dir,
                     gating_id = gating_id)

  for (f in c("2014-07-04T00-00-00+00-00.1H.vct.parquet",
              "2014-07-04T01-00-00+00-00.1H.vct.parquet")) {
    expected <- arrow::read_parquet(file.path(x$vct.one.input.dir, f))  # legacy lookup
    got <- arrow::read_parquet(file.path(x$vct.output.dir, f))
    # Same rows, columns and population assignments: gating does not depend
    # on the size conversion
    expect_equal(dim(got), dim(expected))
    expect_equal(names(got), names(expected))
    pop_cols <- grep("^pop_q", names(got), value = TRUE)
    expect_equal(got[, pop_cols], expected[, pop_cols])
    # Size and carbon come from the polynomial calibration
    for (col in grep("^(diam|Qc)_", names(got), value = TRUE)) {
      v <- got[[col]]
      expect_true(all(is.na(v) | (is.finite(v) & v > 0)))
    }
    expect_false(isTRUE(all.equal(got$diam_mid_q50, expected$diam_mid_q50)))
  }

  # Stored VCT values equal a direct conversion of each particle's fsc_small
  # with the bead value used for that file and quantile
  vct <- dplyr::bind_rows(lapply(
    list.files(x$vct.output.dir, pattern = "\\.vct\\.parquet$", full.names = TRUE),
    arrow::read_parquet
  ))
  n_checked <- 0
  for (fid in unique(as.character(vct$file_id))) {
    p <- plan[plan$file_id == fid, ]
    for (quant in popcycle:::QUANTILES) {
      rows <- vct[as.character(vct$file_id) == fid & vct[[paste0("q", quant)]], ]
      if (nrow(rows) == 0) next
      direct <- size_carbon_conversion(
        as.data.frame(rows[, "fsc_small"]),
        beads_fsc = p[[paste0("beads_fsc_", quant)]][1], inst = p$inst[1]
      )
      expect_equal(rows[[paste0("diam_mid_q", quant)]], direct$diam_mid)
      expect_equal(rows[[paste0("Qc_upr_q", quant)]], direct$Qc_upr)
      n_checked <- n_checked + nrow(rows)
    }
  }
  expect_true(n_checked > 0)

  # VCT summary statistics are computed from the new values
  vct_stats <- get_vct_table(db)
  expect_true(nrow(vct_stats) > 0)
  expected_stats <- get_vct_table(x$db.full.one)
  expect_equal(nrow(vct_stats), nrow(expected_stats))
  expect_equal(vct_stats$count, expected_stats$count)
  expect_true(all(is.finite(vct_stats$diam_mid_med)))
  expect_true(all(is.finite(vct_stats$Qc_mid_mean)))

  tearDown(x)
})

# ---- Abundance calibration ---------------------------------------------------------

test_that("Abundance calibration tables are consistent", {
  calib <- read_calib_csv()
  expect_true(all(c("cruise", "inst", "pop", "log10_oe_cruise", "a") %in% names(calib)))
  expect_type(calib$inst, "character")
  expect_equal(anyDuplicated(calib[, c("cruise", "pop")]), 0)
  expect_true(all(calib$pop %in% c("prochloro", "synecho", "picoeuk")))
  expect_equal(calib$a, round(10^-calib$B, 3), tolerance = 1e-3)

  b <- read_opp_evt_exponent_csv()
  expect_equal(anyDuplicated(b[, c("pop", "instrument")]), 0)
  expect_true(all(c("130", "740", "751", "989") %in% b$instrument))
  expect_true(all(b$b > 0))

  model <- read_calib_model_csv()
  expect_setequal(model$pop, c("prochloro", "synecho", "picoeuk"))
  expect_true(all(model$log10_oe_min < model$log10_oe_max))

  hot <- read_hot_laser_csv()
  expect_equal(nrow(hot), 1)
  expect_true(hot$D < 0)
})

# Small calibration tables for the tests
test_calib <- function() {
  list(
    calib = data.frame(
      cruise = "C1", inst = "740", pop = c("prochloro", "synecho", "picoeuk"),
      log10_oe_cruise = -2, a = c(2, 0.5, 0.25)
    ),
    exponents = data.frame(pop = c("prochloro", "synecho"), instrument = "740", b = c(1, 0.5)),
    model = data.frame(
      pop = c("prochloro", "synecho", "picoeuk"), intercept = c(0.6, 0.2, -0.5),
      slope = c(0.3, 0, -0.4), log10_oe_min = -3, log10_oe_max = -1.8, rms_log10 = 0.1
    ),
    hot_laser = data.frame(pop = "prochloro", inst = "740", first_hot = 294, last_hot = 332, D = -0.4)
  )
}

test_that("Abundance calibration factors from the table", {
  t <- test_calib()
  got <- get_abundance_calibration("C1", calib = t$calib, exponents = t$exponents,
                                   model = t$model, hot_laser = t$hot_laser)
  expect_equal(got$pop, c("prochloro", "synecho", "picoeuk"))
  expect_equal(got$a, c(2, 0.5, 0.25))
  expect_equal(got$b, c(1, 0.5, 0))  # no exponent for picoeuk -> 0
  expect_equal(got$source, rep("table", 3))
  # No cruise ratio needed for a cruise in the table; a different ratio warns once
  expect_silent(get_abundance_calibration("C1", "740", opp_evt_ratio = 10^-2.05, calib = t$calib,
                                          exponents = t$exponents, model = t$model, hot_laser = t$hot_laser))
  expect_warning(get_abundance_calibration("C1", "740", opp_evt_ratio = 10^-2.5, calib = t$calib,
                                           exponents = t$exponents, model = t$model, hot_laser = t$hot_laser),
                 "differs from the one of the calibration table")
})

test_that("Abundance calibration factors from the cruise-level model", {
  t <- test_calib()
  args <- list(calib = t$calib, exponents = t$exponents, model = t$model, hot_laser = t$hot_laser)
  got <- do.call(get_abundance_calibration, c(list("NEW", "740", opp_evt_ratio = 10^-2.5), args))
  expect_equal(got$a, 10^-c(0.6 + 0.3 * -2.5, 0.2, -0.5 - 0.4 * -2.5))
  expect_equal(got$source, rep("model", 3))
  # cruise OPP/EVT clamped to the fitted range
  low <- do.call(get_abundance_calibration, c(list("NEW", "740", opp_evt_ratio = 1e-5), args))
  expect_equal(low$a[1], 10^-(0.6 + 0.3 * -3))
  # other instrument: b = 0
  got751 <- do.call(get_abundance_calibration, c(list("NEW", "751", opp_evt_ratio = 10^-2.5), args))
  expect_equal(got751$b, c(0, 0, 0))
  # HOT laser deficit for Prochlorococcus on HOT cruises of the laser period, instrument 740 only
  hot <- do.call(get_abundance_calibration, c(list("HOT300", "740", opp_evt_ratio = 10^-2.5), args))
  expect_equal(hot$a, got$a * c(10^0.4, 1, 1))
  expect_equal(do.call(get_abundance_calibration, c(list("HOT-294", "740", opp_evt_ratio = 10^-2.5), args))$a, hot$a)
  expect_equal(do.call(get_abundance_calibration, c(list("HOT335", "740", opp_evt_ratio = 10^-2.5), args))$a, got$a)
  expect_equal(do.call(get_abundance_calibration, c(list("HOT300", "751", opp_evt_ratio = 10^-2.5), args))$a, got$a)
  # no table entry and no ratio: nothing to calibrate
  expect_equal(nrow(do.call(get_abundance_calibration, c(list("NEW", "740"), args))), 0)
  # instrument needed when the cruise is not in the table
  expect_error(do.call(get_abundance_calibration, c(list("NEW", opp_evt_ratio = 0.01), args)), "instrument")
})

test_that("Installed abundance calibration resolves a known cruise", {
  got <- get_abundance_calibration("TN412_130")
  calib <- read_calib_csv()
  want <- calib[calib$cruise == "TN412_130", ]
  expect_equal(got$a, want$a[match(got$pop, want$pop)])
  expect_equal(got$b, c(1.492, 0.766, 0.944))
})

test_that("Stat table abundance calibration", {
  t <- test_calib()
  ratios <- c(0.005, 0.01, 0.04)  # per file; cruise median 0.01 = 10^-2
  stat <- expand.grid(time = 1:3, quantile = c(2.5, 50), pop = c("prochloro", "synecho", "picoeuk", "croco"),
                      stringsAsFactors = FALSE)
  stat$opp_evt_ratio <- ratios[stat$time] * ifelse(stat$quantile == 50, 2, 1)
  stat$n_count <- 100 * stat$time
  stat$flow_rate <- 0.1
  stat$flow_rate_se <- 0.01
  stat$file_duration <- 180
  stat$abundance <- -1
  stat$abundance_se <- -1

  # quantile 50 has a different cruise OPP/EVT ratio from the table: warning
  expect_warning(
    got <- suppressMessages(stat_calibration(stat, "C1", calib = t$calib, exponents = t$exponents,
                                             model = t$model, hot_laser = t$hot_laser)),
    "quantile 2.5"
  )
  vol <- 1000 * 0.1 * 180 / 60
  for (q in c(2.5, 50)) {
    rc <- 0.01 * ifelse(q == 50, 2, 1)
    for (p in c("prochloro", "synecho", "picoeuk")) {
      i <- got$quantile == q & got$pop == p
      a <- t$calib$a[t$calib$pop == p]
      b <- c(prochloro = 1, synecho = 0.5, picoeuk = 0)[[p]]
      want <- a * got$n_count[i] / (vol * rc) * (got$opp_evt_ratio[i] / rc)^-b
      expect_equal(got$abundance[i], want)
    }
  }
  # b = 1 is the per-file virtual core
  i <- got$pop == "prochloro"
  expect_equal(got$abundance[i], 2 * got$n_count[i] / (vol * got$opp_evt_ratio[i]))
  # populations not calibrated are unchanged
  expect_equal(got$abundance[got$pop == "croco"], rep(-1, 6))
  # abundance SE follows the abundance
  i <- got$pop != "croco"
  expect_equal(got$abundance_se[i], got$abundance[i] * 0.1)

  # the cruise OPP/EVT ratio is the median of unflagged files only: flagged
  # files with a low ratio change neither the warning nor the abundance
  s25 <- stat[stat$quantile == 2.5, ]
  s25$flag <- 0
  bad <- s25[s25$time %in% 1:2, ]
  bad$time <- bad$time + 3
  bad$opp_evt_ratio <- 1e-5
  bad$flag <- 1
  flagged <- rbind(s25, bad)
  expect_silent(got_f <- suppressMessages(stat_calibration(flagged, "C1", calib = t$calib, exponents = t$exponents,
                                                           model = t$model, hot_laser = t$hot_laser)))
  i <- got_f$time %in% 1:3
  want <- got[got$quantile == 2.5, ]
  expect_equal(got_f$abundance[i], want$abundance[match(paste(got_f$time[i], got_f$pop[i]),
                                                       paste(want$time, want$pop))])
  # all files are used when none is unflagged
  flagged$flag <- 1
  expect_warning(suppressMessages(stat_calibration(flagged, "C1", calib = t$calib, exponents = t$exponents,
                                                   model = t$model, hot_laser = t$hot_laser)), "differs")
})

test_that("Clean stat table uses quantile 2.5 by default, with calibrated abundance", {
  x <- setUp()
  db <- x$db.full.one
  clean <- suppressMessages(get_clean_stat_table(db))
  stat <- get_stat_table(db)
  stat <- stat[stat$quantile == 2.5, ]
  want <- suppressMessages(stat_calibration(stat, get_cruise(db), inst = get_inst(db)))
  want <- want[want$flag == 0 & want$pop == "prochloro", ]
  got <- clean[clean$pop == "prochloro", ]
  expect_equal(got$abundance, want$abundance[match(got$time, want$time)])
  # another quantile on request
  clean50 <- suppressMessages(get_clean_stat_table(db, quantile = 50))
  expect_equal(nrow(clean50), nrow(clean))
  expect_false(isTRUE(all.equal(clean50$abundance, clean$abundance)))
  expect_error(suppressMessages(get_clean_stat_table(db, quantile = 10)), "quantile 10")
  # default per-population refractive index: lwr for cyanobacteria, mid for picoeuk
  expect_equal(REFRAC_INDEX[c("prochloro", "synecho", "croco", "picoeuk")],
               c(prochloro = "lwr", synecho = "lwr", croco = "lwr", picoeuk = "mid"))
  for (p in c("prochloro", "synecho", "croco", "picoeuk")) {
    n <- REFRAC_INDEX[[p]]
    w <- stat[stat$flag == 0 & stat$pop == p, ]
    g <- clean[clean$pop == p, ]
    expect_equal(g$diam, w[[paste0("diam_", n, "_med")]][match(g$time, w$time)])
    expect_equal(g$Qc, w[[paste0("Qc_", n, "_med")]][match(g$time, w$time)])
  }
  # one alias for all populations on request
  clean_mid <- suppressMessages(get_clean_stat_table(db, refracindex = "mid"))
  for (p in c("prochloro", "picoeuk")) {
    w <- stat[stat$flag == 0 & stat$pop == p, ]
    g <- clean_mid[clean_mid$pop == p, ]
    expect_equal(g$diam, w$diam_mid_med[match(g$time, w$time)])
  }
  # or a custom vector named by population
  custom <- c(prochloro = "upr", synecho = "mid", croco = "mid", picoeuk = "lwr")
  clean_custom <- suppressMessages(get_clean_stat_table(db, refracindex = custom))
  g <- clean_custom[clean_custom$pop == "picoeuk", ]
  w <- stat[stat$flag == 0 & stat$pop == "picoeuk", ]
  expect_equal(g$diam, w$diam_lwr_med[match(g$time, w$time)])
  expect_error(suppressMessages(get_clean_stat_table(db, refracindex = "1.41")))
  expect_error(suppressMessages(get_clean_stat_table(db, refracindex = c(prochloro = "lwr"))), "synecho")
  tearDown(x)
})

test_that("Refractive index per population", {
  expect_equal(refrac_index_for_pops("mid", c("prochloro", "picoeuk")), c(prochloro = "mid", picoeuk = "mid"))
  expect_equal(refrac_index_for_pops(pops = c("picoeuk", "prochloro")), c(picoeuk = "mid", prochloro = "lwr"))
  expect_equal(refrac_index_for_pops(as.list(REFRAC_INDEX), "croco"), c(croco = "lwr"))
  expect_error(refrac_index_for_pops("1.41", "prochloro"), "lwr, mid or upr")
  expect_error(refrac_index_for_pops(c("lwr", "mid"), "prochloro"), "named")
})
