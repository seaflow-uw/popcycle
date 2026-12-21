#' Calculation of flow rate based on stream pressure measured by SeaFlow and the ratio of the detectable region
#'
#' @param  a vector that contains stream pressure measured by SeaFlow (available in SFL table and STAT table).
#' @param inst Instrument serial. If not provided this will attempt to be
#'   parsed from the SFL file name (<cruise>_<serial>.sfl).
#' @return A dataframe with flow rate estimates
#' @export
flowrate <- function(stream_pressure, inst=inst){

  load(system.file("flowrate", paste0("lm_",inst),package="popcycle"))
    fr <- predict(reg, newdata=data.frame(measured.pressure=log10(stream_pressure)),interval="predict")

    # ratio of the volume of the stream analyzed by the laser (aka, detectable region) to the whole water stream (200 µm nozzle) for that instrument
    drr <- read.csv(system.file("flowrate", "detectable_region.csv",package="popcycle"))
    drr.mean <- mean(drr[which(drr$seaflow_serial == inst), "detectable_region_ratio"])
    drr.sd <- sd(drr[which(drr$seaflow_serial == inst), "detectable_region_ratio"])

    flow_rate <- drr.mean * 10^fr[,"fit"]  # mL min-1
    flow_rate.sd <- flow_rate * sqrt((log(10) * matrixStats::rowSds(fr))^2 + (drr.sd /drr.mean)^2) # uncertainties Antilog, base 10 : y=10^a so Sy= log(10) * y * Sa

    return(data.frame(cbind(flow_rate, flow_rate.sd)))
}




#' Estimate cell diameter and carbon cell quotas and biomass of phytoplankton populations based on normalized forward scatter to 1-µm beads used as internal standard
#'
#' By default, forward scatter normalized to 1-µm beads is converted to
#' equivalent spherical diameter (µm) and carbon quota (pgC cell-1) with the
#' polynomials of the Mie-based calibration
#' (https://github.com/seaflow-uw/seaflow-fsc-calibration), see
#' \code{\link{read_scatter_calib_csv}}. Normalized scatter outside the
#' calibrated range is clamped to the range limits. If a Mie theory lookup
#' table is provided with \code{mie}, the legacy lookup-table conversion is used
#' instead.
#'
#' @param opp Table that contains fsc_small values (transformed data).
#' @param beads_fsc Values of the fsc_small for beads (transformed data).
#' @param inst Instrument serial number
#' @param mie Optional legacy Mie theory lookup dataframe (see
#'   \code{\link{read_mie_csv}}). If provided, it is used instead of the
#'   polynomial calibration.
#' @param calib Optional polynomial calibration dataframe. If NULL, the
#'   installed table returned by \code{\link{read_scatter_calib_csv}} is used.
#' @return A dataframe with cell size and carbon cell quotas
#' @export
size_carbon_conversion <- function(opp, beads_fsc, inst, mie = NULL, calib = NULL){
    was_tibble <- FALSE
    if ("tbl_df" %in% class(opp)) {
      opp <- as.data.frame(opp)
    }
    if (is.null(mie)) {
      return(size_carbon_conversion_poly(opp, beads_fsc, inst, calib))
    }

    # Legacy conversion: find closest matches in Mie lookup table
    id <- findInterval(opp[,"fsc_small"]/as.numeric(beads_fsc), mie$scatter, all.inside = TRUE)

    #convert scatter to diameter and Qc
    for (quant in c("_lwr", "_mid", "_upr")) {
      diams <- mie[id, paste0("diam_", inst, quant)]
      if (is.null(diams)) {
        stop(paste0("missing entry in mie table for ", paste0("diam_", inst, quant)))
      }
      opp[, paste0("diam", quant)] <- diams

      qcs <- mie[id, paste0("Qc_", inst, quant)]
      if (is.null(qcs)) {
        stop(paste0("missing entry in mie table for ", paste0("Qc_", inst, quant)))
      }
      opp[, paste0("Qc", quant)] <- qcs
    }

    if (was_tibble) {
      opp <- tibble::as_tibble(opp)
    }

  return(opp)
}

# Polynomial conversion of normalized forward scatter to diameter and Qc.
# For each refractive index ("lwr", "mid", "upr"):
#   log10(y) = sum_k a_k * log10(s)^k
# with s = fsc_small / beads_fsc clamped to [scatter_min, scatter_max].
# Adds columns in the same order as the legacy lookup-table conversion:
# diam_lwr, Qc_lwr, diam_mid, Qc_mid, diam_upr, Qc_upr.
size_carbon_conversion_poly <- function(opp, beads_fsc, inst, calib = NULL) {
  if (is.null(calib)) {
    calib <- read_scatter_calib_csv()
  }
  inst <- as.character(inst)
  scatter <- opp[, "fsc_small"] / as.numeric(beads_fsc)

  for (quant in c("lwr", "mid", "upr")) {
    for (variable in c("diameter", "Qc")) {
      row <- calib[as.character(calib$instrument) == inst &
                     calib$index == quant &
                     calib$variable == variable, ]
      colname <- paste0(ifelse(variable == "diameter", "diam", "Qc"), "_", quant)
      if (nrow(row) != 1) {
        stop(paste0("missing entry in scatter calibration table for instrument ",
                    inst, ", ", colname))
      }
      coefs <- as.numeric(row[1, grep("^a[0-9]+$", names(row))])
      s <- pmin(pmax(scatter, row$scatter_min), row$scatter_max)
      opp[, colname] <- 10^eval_polynomial(coefs, log10(s))
    }
  }

  return(opp)
}

# Evaluate a polynomial with coefficients in increasing order (a0, a1, ...)
# at x using Horner's method. Vectorized over x.
eval_polynomial <- function(coefs, x) {
  y <- rep(coefs[length(coefs)], length(x))
  for (k in rev(seq_len(length(coefs) - 1))) {
    y <- y * x + coefs[k]
  }
  y[is.na(x)] <- NA
  return(y)
}

# Populations covered by the abundance calibration
ABUNDANCE_CALIB_POPS <- c("prochloro", "synecho", "picoeuk")

#' Default refractive index of each population for curated products
#'
#' Used by get_clean_stat_table() and executable_scripts/grid.R. Cyanobacteria
#' (Prochlorococcus, Synechococcus, Crocosphaera) use "lwr" (n = 1.41) and
#' picoeukaryotes "mid" (n = 1.38). This gives SeaFlow field carbon quotas
#' consistent with the Influx (n = 1.38) for every population (2026-12 analysis
#' of SeaFlow/Influx field matchups). Beads and unknown particles use "mid".
#' The same for every cruise.
#' @export
REFRAC_INDEX <- c(prochloro = "lwr", synecho = "lwr", croco = "lwr",
                  picoeuk = "mid", beads = "mid", unknown = "mid")

#' Refractive index alias for each population
#'
#' @param refracindex Either one alias ("lwr", "mid" or "upr") applied to all
#'   populations, or a named vector with one alias per population, such as
#'   REFRAC_INDEX (default).
#' @param pops Populations to return an alias for.
#' @return Named character vector of aliases, one per population in pops.
#' @export
refrac_index_for_pops <- function(refracindex = REFRAC_INDEX, pops = names(REFRAC_INDEX)) {
  refracindex <- unlist(refracindex)
  if (length(refracindex) == 1 && is.null(names(refracindex))) {
    refracindex <- stats::setNames(rep(refracindex, length(pops)), pops)
  }
  if (is.null(names(refracindex))) {
    stop("refracindex must be one alias or a vector named by population")
  }
  missing_pops <- setdiff(pops, names(refracindex))
  if (length(missing_pops) > 0) {
    stop("no refractive index for population(s): ", paste(missing_pops, collapse = ", "))
  }
  out <- refracindex[pops]
  if (!all(out %in% c("lwr", "mid", "upr"))) {
    stop("refractive index must be lwr, mid or upr, got: ", paste(unique(out), collapse = ", "))
  }
  return(out)
}

# OPP filtering quantile the abundance calibration was derived for, used by
# default for curated products (get_clean_stat_table(), csv_convert(), grid.R)
ABUNDANCE_CALIB_QUANTILE <- 2.5

# Largest difference (log10) between the cruise-median OPP/EVT ratio of the data
# and the one the calibration table was derived from before warning
ABUNDANCE_CALIB_OE_TOLERANCE <- 0.1

#' Abundance calibration factors for one cruise
#'
#' Resolves, for each of prochloro, synecho and picoeuk, the factor \code{a}
#' and the OPP/EVT exponent \code{b} of the Influx-free abundance correction
#' (https://github.com/seaflow-uw/seaflow-virtualcore, 2.Abundance_calibration):
#'
#' \deqn{abundance^* = a \cdot \frac{n}{V \cdot r_c} \cdot (r_f / r_c)^{-b}}
#'
#' where \eqn{n} is the cell count of a file, \eqn{V} the analysed volume,
#' \eqn{r_f} the file OPP/EVT ratio and \eqn{r_c} the cruise-median OPP/EVT ratio.
#'
#' \code{a} comes from the calibration table when the cruise is in it.
#' Otherwise it is predicted from the cruise-median OPP/EVT ratio with the
#' cruise-level model (\code{a = 10^-B}, \code{B = intercept + slope * log10(r_c)},
#' log10(r_c) clamped to the fitted range), plus the HOT laser deficit for
#' Prochlorococcus on HOT cruises of the laser period. \code{b} depends on
#' population and instrument (0 for instruments not in the exponent table).
#'
#' The factors were derived for OPP filtering with the time-varying
#' (7-h smoothed) bead location and quantile 2.5.
#'
#' @param cruisename Cruise name.
#' @param inst Instrument serial. If NULL, read from the calibration table.
#' @param opp_evt_ratio Cruise-median OPP/EVT ratio of the data, over unflagged
#'   files (flag == 0) as for the calibration table. Needed for
#'   cruises not in the calibration table; for cruises in the table it is only
#'   compared with the ratio the table was derived from.
#' @param calib Calibration table. If NULL, read with read_calib_csv().
#' @param exponents OPP/EVT exponent table. If NULL, read with read_opp_evt_exponent_csv().
#' @param model Cruise-level model table. If NULL, read with read_calib_model_csv().
#' @param hot_laser HOT laser table. If NULL, read with read_hot_laser_csv().
#' @return A tibble with columns pop, a, b and source ("table" or "model"),
#'   one row per population that could be calibrated.
#' @export
get_abundance_calibration <- function(cruisename, inst = NULL, opp_evt_ratio = NULL, calib = NULL,
                                      exponents = NULL, model = NULL, hot_laser = NULL) {
  if (is.null(calib)) calib <- read_calib_csv()
  if (is.null(exponents)) exponents <- read_opp_evt_exponent_csv()
  if (is.null(model)) model <- read_calib_model_csv()
  if (is.null(hot_laser)) hot_laser <- read_hot_laser_csv()
  if (!all(c("cruise", "pop", "a") %in% names(calib))) {
    stop("abundance calibration table must have columns cruise, pop and a")
  }

  rows <- calib[calib$cruise == cruisename, , drop = FALSE]
  if (is.null(inst)) {
    inst <- unique(as.character(rows$inst))
    if (length(inst) != 1) {
      stop("instrument serial must be provided for ", cruisename, " (not found in the calibration table)")
    }
  }
  inst <- as.character(inst)
  if ("inst" %in% names(rows) && nrow(rows) > 0 && any(as.character(rows$inst) != inst)) {
    warning("instrument ", inst, " differs from the calibration table entry for ", cruisename,
            " (", paste(unique(rows$inst), collapse = ", "), ")")
  }
  if (!is.null(opp_evt_ratio) && !(is.finite(opp_evt_ratio) && opp_evt_ratio > 0)) {
    stop("cruise-median OPP/EVT ratio must be a positive number")
  }

  out <- list()
  table_oe <- NA
  for (phyto in ABUNDANCE_CALIB_POPS) {
    row <- rows[rows$pop == phyto, , drop = FALSE]
    if (nrow(row) > 1) {
      stop("more than one abundance calibration entry for ", cruisename, ", ", phyto)
    }
    if (nrow(row) == 1) {
      a <- row$a
      source <- "table"
      if (!is.null(opp_evt_ratio) && "log10_oe_cruise" %in% names(row) && !is.na(row$log10_oe_cruise)) {
        table_oe <- row$log10_oe_cruise
      }
    } else if (!is.null(opp_evt_ratio)) {
      m <- model[model$pop == phyto, , drop = FALSE]
      if (nrow(m) != 1) {
        stop("no single entry for ", phyto, " in the abundance calibration model table")
      }
      x <- min(max(log10(opp_evt_ratio), m$log10_oe_min), m$log10_oe_max)
      B <- m$intercept + m$slope * x
      B <- B + hot_laser_deficit(cruisename, inst, phyto, hot_laser)
      a <- 10^-B
      source <- "model"
    } else {
      next
    }
    e <- exponents[exponents$pop == phyto & as.character(exponents$instrument) == inst, , drop = FALSE]
    if (nrow(e) > 1) {
      stop("more than one OPP/EVT exponent for ", phyto, ", instrument ", inst)
    }
    b <- if (nrow(e) == 1) e$b else 0
    out[[phyto]] <- tibble::tibble(pop = phyto, a = a, b = b, source = source)
  }
  if (!is.na(table_oe) && abs(log10(opp_evt_ratio) - table_oe) > ABUNDANCE_CALIB_OE_TOLERANCE) {
    warning(sprintf(
      paste0("%s: cruise-median OPP/EVT ratio of the data (log10 %.3f) differs from the one of the ",
             "calibration table (log10 %.3f). The data were probably filtered differently from the ",
             "calibration (7-h smoothed bead location, quantile 2.5), and the table factors may not apply."),
      cruisename, log10(opp_evt_ratio), table_oe
    ))
  }
  if (length(out) == 0) {
    return(tibble::tibble(pop = character(), a = numeric(), b = numeric(), source = character()))
  }
  return(dplyr::bind_rows(out))
}

# HOT laser deficit (log10) for a cruise not in the calibration table, 0 if none
hot_laser_deficit <- function(cruisename, inst, phyto, hot_laser) {
  if (!grepl("^HOT-?[0-9]+$", cruisename)) {
    return(0)
  }
  hot_n <- as.integer(sub("^HOT-?", "", cruisename))
  h <- hot_laser[hot_laser$pop == phyto & as.character(hot_laser$inst) == inst &
                 hot_n >= hot_laser$first_hot & hot_n <= hot_laser$last_hot, , drop = FALSE]
  if (nrow(h) == 0) {
    return(0)
  }
  return(h$D[1])
}

# Cruise-median OPP/EVT ratio of a stat table (one quantile): median of the
# per-file ratios of unflagged files (flag == 0) when the table has a flag
# column and at least one unflagged file, as for the calibration table; of all
# files otherwise.
cruise_opp_evt_ratio <- function(stat) {
  # one ratio per file (it is repeated for each population)
  files <- !duplicated(stat$time)
  if ("flag" %in% names(stat)) {
    clean <- files & !is.na(stat$flag) & as.character(stat$flag) == "0"
    if (any(clean)) {
      files <- clean
    }
  }
  return(stats::median(stat$opp_evt_ratio[files], na.rm = TRUE))
}

#' Calibrate abundance in a stat table
#'
#' Applies the Influx-free abundance correction (see get_abundance_calibration())
#' to prochloro, synecho and picoeuk. For each file, quantile and population:
#'
#' \code{abundance = a * n_count / (1000 * r_c * flow_rate * file_duration / 60) * (r_f / r_c)^-b}
#'
#' where \code{r_f} is the file OPP/EVT ratio and \code{r_c} the median of the
#' per-file ratios for that quantile. When the stat table has a flag column,
#' \code{r_c} is the median over unflagged files (flag == 0), as for the
#' calibration table, so it does not change when flagged files are removed
#' afterwards (get_stat_table() uses all files). Note that the
#' uncalibrated Prochlorococcus abundance of get_stat_table() uses the per-file
#' ratio; the calibrated one uses r_c with the exponent b (b close to 1 is close
#' to per-file). \code{abundance_se} is recomputed. Other populations are not changed.
#' The factors were derived for quantile 2.5; to calibrate only that quantile,
#' subset the stat table first (as get_clean_stat_table() and csv_convert() do).
#'
#' @param stat The stat table returned from get_stat_table()
#' @param cruisename Name of the cruise (returned from get_cruise()).
#' @param inst Instrument serial. If NULL, read from the calibration table.
#' @param calib Optional calibration table (see read_calib_csv()).
#' @param exponents Optional OPP/EVT exponent table (see read_opp_evt_exponent_csv()).
#' @param model Optional cruise-level model table (see read_calib_model_csv()).
#' @param hot_laser Optional HOT laser table (see read_hot_laser_csv()).
#' @return The stat table with calibrated abundance.
#' @export
stat_calibration <- function(stat, cruisename, inst = NULL, calib = NULL, exponents = NULL,
                             model = NULL, hot_laser = NULL) {
  needed <- c("time", "pop", "n_count", "opp_evt_ratio", "flow_rate", "file_duration")
  missing_cols <- setdiff(needed, names(stat))
  if (length(missing_cols) > 0) {
    stop("stat table is missing columns: ", paste(missing_cols, collapse = ", "))
  }
  if (is.null(calib)) calib <- read_calib_csv()

  quantiles <- if ("quantile" %in% names(stat)) stat$quantile else rep(NA_real_, nrow(stat))
  for (q in unique(quantiles)) {
    qindex <- if (is.na(q)) is.na(quantiles) else (!is.na(quantiles) & quantiles == q)
    ratio <- cruise_opp_evt_ratio(stat[qindex, , drop = FALSE])
    factors <- get_abundance_calibration(
      cruisename, inst = inst, opp_evt_ratio = ratio, calib = calib,
      exponents = exponents, model = model, hot_laser = hot_laser
    )
    for (i in seq_len(nrow(factors))) {
      f <- factors[i, ]
      # message(sprintf(
      #   "Calibrated abundance for %s%s: a = %.3f (%s), b = %.3f, cruise OPP/EVT = %.5f",
      #   f$pop, ifelse(is.na(q), "", paste0(" (quantile ", q, ")")), f$a, f$source, f$b, ratio
      # ))
      id <- which(qindex & stat$pop == f$pop)
      vc <- ratio * (stat$opp_evt_ratio[id] / ratio)^f$b
      stat$abundance[id] <- f$a * stat$n_count[id] /
        (1000 * vc * stat$flow_rate[id] * stat$file_duration[id] / 60)  # cells µL-1
    }
  }
  if (all(c("abundance_se", "flow_rate_se") %in% names(stat))) {
    stat$abundance_se <- stat$abundance * stat$flow_rate_se / stat$flow_rate  # cells µL-1
  }

  return(stat)
}
