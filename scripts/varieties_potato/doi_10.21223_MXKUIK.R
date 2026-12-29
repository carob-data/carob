carob_script <- function(path) {
  
"
Dataset for: New Resistant Potato Varieties to Late Blight and High Quality for French Fries generated in Peru

Ten potato clones from the B3C1 and B3C2 populations and two Peruvian varieties
(UNICA and Canchan) were evaluated in 13 experiments in farmers' fields in Peru
during 2019-2020 and 2020-2021, using a randomized complete block design with three replications.
"

issues <- "
	20 of the 60 yields in La Paccha and Yanac differ from those in doi:10.21223/H8E8KL, and replicates have other numbers.
	MTYNA does not match the weight per plot for 7 plots (Chinchao 109 and 306; La Paccha 104, 109, 201, 205 and 207; all in 2019-2020), and TTYNA does not match for La Paccha 104, while TTYA and MTYA do.
	The total weight is not the sum of the marketable and non-marketable weight in Chinchao plot 306 and La Paccha plots 109, 205 and 207. In La Paccha plot 109 the marketable yield is higher than the total yield.
"

notes <- "
	duplicate_in: the trials in La Paccha and Yanac (2020-2021), 60 records, are also in doi:10.21223/H8E8KL.
	yield and yield_marketable are the observed yields, computed as TTWP / 45 m2 and MTWP / 45 m2. This is the same as TTYNA and MTYNA, except for the 7 plots listed under issues.
	yield_adj is the source's yield adjusted for missing plants (TTYA).
	The number of tubers planted per plot (150) is not in the source. It is the number that was used to compute TTYA, and it is given in doi:10.21223/H8E8KL.
	NOT PROCESSED: marketable yield adjusted for missing plants (MTYA).
"
  
  uri <- "doi:10.21223/MXKUIK"
  group <- "varieties_potato"
  
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major = 1,  minor = 1,
    data_organization = "CIP; UNALM",
    publication = NA,
    related_to = "overlaps:doi_10.21223_H8E8KL",
    project = NA,
    design = "randomized complete block design",
    data_type = "experiment",
    treatment_vars = "variety",
    response_vars = "yield",
    notes = NA,
    carob_contributor = "Maryam Yahya",
    carob_LLM = "Claude Opus 5.6",
    carob_date = "2026-08-27",
    carob_completion = 90,
    carob_effort = 1.5
  )
  
  # Source file
  f1 <- ff[basename(ff) == "01_Data_Adaptation_and_Efficiency_Trials.xlsx"]
  
  # Read source data
  r1 <- carobiner::read.excel(f1, na = c("", "#N/D", "#DIV/0!", "NA"))
  
  # Estimated from Google Maps
  coords <- data.frame(
    Locality = c("Chinchao", "Chugay", "La Paccha", "Majes", "Majes1", "Majes2",
                 "Quilcas", "Santa Rita", "Jauja", "Yanac"),
    latitude = c(-9.63333, -7.78167, -6.51181, -16.36250, -16.36250, -16.36250,
                 -11.93749, -12.00000, -11.77500, -7.80000),
    longitude = c(-76.0667, -77.8683, -78.92879, -72.19111, -72.19111, -72.19111,
                  -75.2593, -75.50000, -75.50000, -77.80000)
  )
  
  d <- data.frame(
    trial_id = paste0("MXKUIK_", r1$Locality, "_", r1$Year),
    plot_id = as.character(r1$Plot),
    rep = as.integer(r1$Rep),
    variety = r1$Clone,
    location = r1$Locality,
    country = "Peru",
    crop = "potato",
    crop_rotation = NA,
    on_farm = TRUE,
    is_survey = FALSE,
    yield_part = "tubers",
    # observed yield from the weight per plot (kg) and the plot size (45 m2), see notes
    yield = r1$TTWP * 10000 / 45,
    yield_marketable = r1$MTWP * 10000 / 45,
    yield_adj = r1$TTYA * 1000,
    # 150 tubers per plot (TTYA = TTYNA * 150 / NPH)
    seed_density = 150 * 10000 / 45,
    plants_lost = 100 * (1 - as.numeric(r1$NPH) / 150),
    yield_moisture = 100 - r1$`DM_Oven_drying_ method`, # Moisture (%) = 100 - dry matter (%)
    yield_isfresh = TRUE,
    planting_date = "2019",
    harvest_date = "2020",
    N_fertilizer = NA,
    P_fertilizer = NA,
    K_fertilizer = NA,
    irrigated = NA,
    # NEW: reducing sugars (%)
    tuber_reducing_sugars = r1$`Reducing_sugars_%`,
    # NEW: French fry color
    fries_color = rowMeans(r1[, c("French_Fry_ color_At_Harvest", "French_Fry_ color_ 90_days_after_harvest")], na.rm=TRUE),
    # NEW: French fry color after blanching (USDA scale 1-5)
    fries_blanching = r1$`French_Fry_ color_Blanching`,
    # NEW: average baked flavor score (1-5, 5=Excellent, 3=Good, 1=Bad)
    tuber_flavor = rowMeans(r1[, grep("^Baked Flavor", names(r1))], na.rm = TRUE),
    # NEW: average baked texture score (5=Floury, 3=Intermediate, 1=Watery)
    tuber_texture = rowMeans(r1[, grep("^Baked_Texture", names(r1))], na.rm=TRUE)
  )
  
  # Convert NaN from rowMeans to NA
  d$tuber_flavor[is.nan(d$tuber_flavor)] <- NA
  d$tuber_texture[is.nan(d$tuber_texture)] <- NA
  
  # Merge coordinates
  d <- merge(d, coords, by.x = "location", by.y = "Locality", all.x = TRUE)
  d$geo_from_source <- FALSE
  
  # Remove rows where all key variables are NA
  #d <- d[!is.na(d$yield), ]
  d$yield_moisture[d$yield_moisture == 100] <- NA

  # two trials that are also in H8E8KL; found by variety and yield
  d$duplicate_in <- ifelse(d$trial_id %in% c("MXKUIK_La Paccha_2020-2021", "MXKUIK_Yanac_2020-2021"), "doi_10.21223_H8E8KL", NA)

  carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
