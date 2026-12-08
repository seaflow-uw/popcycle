# Abundance calibration

Influx-free abundance calibration from
[seaflow-virtualcore/2.Abundance_calibration](https://github.com/seaflow-uw/seaflow-virtualcore/tree/master/2.Abundance_calibration)
(files copied from its `output/` folder). For each 3-min file and population
(prochloro, synecho, picoeuk):

```
abundance = a * n_count / (volume * r_c) * (r_f / r_c)^-b
```

where `volume` is the analysed volume, `r_f` the file OPP/EVT ratio and `r_c` the
cruise-median OPP/EVT ratio (b = 1 is the per-file virtual core, b = 0 the
cruise-median virtual core).

| File | Content | Reader |
|---|---|---|
| `abundance-calibration.csv` | `a = 10^-B` per cruise and population | `read_calib_csv()` |
| `opp-evt-exponent.csv` | `b` per population and instrument (0 if absent) | `read_opp_evt_exponent_csv()` |
| `abundance-calibration-model.csv` | for cruises not in the table: `B = intercept + slope * log10(r_c)`, log10(r_c) clamped to [`log10_oe_min`, `log10_oe_max`] | `read_calib_model_csv()` |
| `hot-laser.csv` | Prochlorococcus deficit `D` added to `B` for HOT cruises `first_hot`–`last_hot` (instrument 740, failing laser) not in the table | `read_hot_laser_csv()` |

`get_abundance_calibration()` resolves `a` and `b` for a cruise;
`stat_calibration()` applies them to the stat table and
`create_volume_table(exponents=)` + `add_abundance()` to gridded data.

The factors are for OPP filtering with the 7-h smoothed bead location and
quantile 2.5, which is therefore the default quantile of the curated products
(`get_clean_stat_table()`, `csv_convert()`, `executable_scripts/grid.R`). A warning is given when the cruise-median OPP/EVT ratio of the data
differs from the one in the table by more than 0.1 (log10).
