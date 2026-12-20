# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# species_number: number of sown cover-crop species in the plot (0 to 4)
# leaf_mass_fraction: ratio of leaf dry mass to total aboveground dry mass in the harvested sample (0 to 1)
# specific_leaf_area: specific leaf area of the cover-crop species at harvest (cm2/g)
# weed_dmy: dry weight aboveground biomass of weeds per plot (kg/ha)
# cover_crop_cover: total visual ground cover of all cover-crop species combined in a plot (%)
# soil_N_min_potential: potential annual soil nitrogen mineralization (kg/ha/year)

carob_script <- function(path) {

"
Experimental data set of cover crop mixture and weed control in tropical summer and winter in Reunion Island.

Weed pressure is a main biotic constraint in tropical agriculture. Cover crop mixtures have increased in popularity to limit weed growth through competition for shared resources but the relation between cover crop diversity and weed suppression is still under debate. This study aimed to assess the impact of increasing cover crops diversity (one to four species) on weed control during two 4-month growing seasons (tropical summer and winter) in Reunion Island. Weed control was expressed in terms of ground cover by weeds and weed aboveground dry mass and linked to cover crop traits in the mixtures.
"

	issues <- "
	Winter_itk.xlsx repeats summer Seed_sowing_density_kgha rows (summer species and 2019-11-12 date); winter seed_rate is left NA.
"

	notes <- "
	Two 4-month cover-crop mixture CRD trials (summer 2019-2020, winter 2020) at CIRAD Bassin Plat, Réunion (Négrier et al. 2023).
	Wide d has one row per component species per plot (8 m2) plus observed bare controls (3 m2); 10 unmeasured summer bare plots omitted.
	Fixed raw bugs: reassigned 32 mislabeled _GUIAB rows in Summer CNAEN height block, dropped duplicate L6_P5_Cover_crop, scaled Winter GUIAB leaf DM fraction * 100.
	Bare plots and 5 unharvested summer units have NA yield; high fresh cover-crop biomass and early heights down to 1 cm are legitimate and kept.
	Long table holds repeated per-species height/cover, plot-level weed/total cover, and identical site-level 0-15/15-30 cm soil chemistry; Meteo.csv RAD J/cm2 -> kJ/m2.
	Missing: P_fertilizer, K_fertilizer; winter cover-crop seed_rate.
	Not processed: NEARPLOT.csv (spatial adjacency); C_to_N_ratio, S_cmol_kg_dry_soil (used for soil_BS); Readme.xlsx, *_design.csv.
"

	uri <- "doi:10.18167/DVN1/WPGRAM"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.25518/1780-4507.20220",
		project = "Siaam",
		design = "CRD",
		data_type = "experiment",
		treatment_vars = "crop;intercrops;species_number",
		response_vars = "yield;dmy_total;dmy_leaves;dmy_stems;weed_biomass;ground_cover;weed_cover;plant_height",
		carob_LLM = "Gemini 4 Neon",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_completion = 92,
		carob_effort = 0
	)

	code_crop <- c(
		GUIAB = "niger",
		PHSAU = "mung bean",
		CNAEN = "jack bean",
		PESGL = "pearl millet",
		AVESG = "black oats",
		BRSCA = "carinata",
		VICVI = "hairy vetch"
	)

	sp_re <- "_(GUIAB|PHSAU|CNAEN|PESGL|AVESG|BRSCA|VICVI)$"
	as_excel_date <- function(x) as.character(as.Date(as.numeric(x), origin="1899-12-30"))

	build_season <- function(season, season_std, trt_bn, obs_bn, sdl_bn, itk_bn) {
		r1 <- read.csv(ff[basename(ff) == trt_bn], sep=";", check.names=FALSE)
		r2 <- read.csv(ff[basename(ff) == obs_bn], sep=";", check.names=FALSE)
		r3 <- read.csv(ff[basename(ff) == sdl_bn], sep=";", check.names=FALSE)
		r4 <- carobiner::read.excel(ff[basename(ff) == itk_bn], col_types="text")

		# Fix two raw data-entry errors in Summer_observation.csv
		if (season == "summer") {
			# Rows 54-163 are the CNAEN Plant_height_cm block (22 plots x 5 dates); every 3rd row from row 69 was mislabeled _GUIAB
			idx_cnaen <- seq_len(nrow(r2)) >= 54L & seq_len(nrow(r2)) <= 163L &
				r2$Variable == "Plant_height_cm" & grepl("_GUIAB$", r2$UNIT_CODE)
			r2$UNIT_CODE[idx_cnaen] <- sub("_GUIAB$", "_CNAEN", r2$UNIT_CODE[idx_cnaen])
			# Remove duplicate L6_P5_Cover_crop rows in the P1 monoculture block (copies of L6_P5_GUIAB)
			dup_cov <- r2$UNIT_CODE == "L6_P5_Cover_crop" & r2$Variable == "Plant_coverage_%" &
				duplicated(paste(r2$UNIT_CODE, r2$OBS_DATE, r2$Variable))
			r2 <- r2[!dup_cov, ]
		}
		if (season == "winter") {
			# Winter GUIAB leaf dry matter content was entered as a 0-1 fraction rather than %
			idx_frac <- r2$Variable == "Leaves_sample_dry_matter_content_%" & as.numeric(r2$Value) < 1
			r2$Value[idx_frac] <- as.numeric(r2$Value[idx_frac]) * 100
		}

		# Trial-level management from *_itk.xlsx
		itk_t <- r4[r4$unit_code == "Trial", ]
		sow_date <- as_excel_date(itk_t$date[itk_t$Variable == "Seed_sowing_method"][1])
		har_date <- as_excel_date(itk_t$date[itk_t$Variable == "Harvest_method"][1])
		fert_date <- as_excel_date(itk_t$date[itk_t$Variable == "Fertilizer_N_amount_kg_ha"][1])
		n_rate <- as.numeric(itk_t$Value[itk_t$Variable == "Fertilizer_N_amount_kg_ha"][1])
		irr_int <- as.integer(itk_t$Value[itk_t$Variable == "Irrigation_frequency_days"][1])
		till_dates <- as_excel_date(itk_t$date[itk_t$Variable == "Soil_tillage_method"])
		till_date_str <- paste(till_dates, collapse=";")
		till_times <- length(till_dates)

		# Treatment metadata per plot
		mix <- r1[r1$factor == "cc_mixture", c("unit_code", "factor_level")]
		nsp <- r1[r1$factor == "nb_cc_species", c("unit_code", "factor_level")]
		names(mix) <- c("plot_id", "mixture")
		names(nsp) <- c("plot_id", "nsp")
		trt <- merge(nsp, mix, by="plot_id", all=TRUE)
		trt$species_number <- as.integer(sub("sp", "", trt$nsp))
		trt$treatment <- ifelse(is.na(trt$mixture), trt$nsp, trt$mixture)

		# Build wide base rows: 1 row per sown component species (from seedlot) + 1 row per observed bare control plot
		sp_rows <- r3[r3$lot_code %in% names(code_crop), c("unit_code", "lot_code")]
		sp_df <- data.frame(
			unit_code = sp_rows$unit_code,
			plot_id = sub(sp_re, "", sp_rows$unit_code),
			sp_code = sp_rows$lot_code,
			crop = unname(code_crop[sp_rows$lot_code])
		)
		obs_bare <- sort(unique(r2$UNIT_CODE[grepl("^L[0-9]+_T[0-9]+$", r2$UNIT_CODE)]))
		bare_df <- data.frame(
			unit_code = obs_bare,
			plot_id = obs_bare,
			sp_code = NA_character_,
			crop = "none"
		)
		base <- rbind(sp_df, bare_df)
		base <- merge(base, trt[, c("plot_id", "species_number", "treatment")], by="plot_id", all.x=TRUE)

		# Partner crops (intercrops) for mixture plots
		base$intercrops <- "none"
		mix_plots <- unique(base$plot_id[base$species_number > 1L])
		for (pid in mix_plots) {
			idx <- which(base$plot_id == pid)
			crops_p <- base$crop[idx]
			for (k in idx) {
				other <- crops_p[crops_p != base$crop[k]]
				base$intercrops[k] <- paste(other, collapse=";")
			}
		}

		# Seed rate (kg/ha): only valid in Summer_itk.xlsx (Winter_itk.xlsx repeats Summer rows)
		base$seed_rate <- ifelse(base$species_number == 0L, 0, NA_real_)
		if (season == "summer") {
			sr <- r4[r4$Variable == "Seed_sowing_density_kgha", c("unit_code", "Value")]
			m_sr <- match(base$unit_code, sr$unit_code)
			base$seed_rate[!is.na(m_sr)] <- as.numeric(sr$Value[m_sr[!is.na(m_sr)]])
		}

		# Extract single-date harvest observations by UNIT_CODE
		get_var <- function(vname) {
			sub <- r2[r2$Variable == vname, c("UNIT_CODE", "Value")]
			m <- match(base$unit_code, sub$UNIT_CODE)
			as.numeric(sub$Value[m])
		}
		fm <- get_var("Aboveground_fresh_mass_kg_m2") * 10000
		dm_pct <- get_var("Aboveground_sample_dry_matter_content_%")
		ldm_pct <- get_var("Leaves_sample_dry_matter_content_%")
		sdm_pct <- get_var("Stem_sample_dry_matter_content_%")
		leaf_frac <- get_var("Leaves_to_aboveground_dry_mass_fraction_sample")
		sla <- get_var("Specific_leaf_area_cm2_g")

		is_bare <- base$species_number == 0L
		dmy_tot <- ifelse(is_bare, NA_real_, fm * dm_pct / 100)

		# Plot-level weed biomass (fresh and dry kg/ha) from _weed units on cover-crop plots and L#_T# on bare plots
		w_fm_raw <- r2[r2$Variable == "Aboveground_fresh_mass_kg_m2" &
			(grepl("_weed$", r2$UNIT_CODE) | grepl("^L[0-9]+_T[0-9]+$", r2$UNIT_CODE)), c("UNIT_CODE", "Value")]
		w_dm_raw <- r2[r2$Variable == "Aboveground_sample_dry_matter_content_%" &
			(grepl("_weed$", r2$UNIT_CODE) | grepl("^L[0-9]+_T[0-9]+$", r2$UNIT_CODE)), c("UNIT_CODE", "Value")]
		w_bio <- merge(
			data.frame(plot_id = sub("_weed$", "", w_fm_raw$UNIT_CODE), weed_biomass = as.numeric(w_fm_raw$Value) * 10000),
			data.frame(plot_id = sub("_weed$", "", w_dm_raw$UNIT_CODE), w_dm_pct = as.numeric(w_dm_raw$Value)),
			by = "plot_id", all = TRUE
		)
		w_bio$weed_dmy <- w_bio$weed_biomass * w_bio$w_dm_pct / 100
		m_w <- match(base$plot_id, w_bio$plot_id)

		d <- data.frame(
			trial_id = season,
			season = season_std,
			plot_id = base$plot_id,
			block_id = sub("_.*", "", base$plot_id),
			unit_code = base$unit_code,
			# Négrier et al. 2023 Methods: cover-crop plots 2 m x 4 m (8 m2); bare weed-control plots 2 m x 1.5 m (3 m2)
			plot_area = ifelse(is_bare, 3, 8),
			plot_length = ifelse(is_bare, 2, 4),
			plot_width = ifelse(is_bare, 1.5, 2),
			treatment = base$treatment,
			species_number = base$species_number,
			crop = base$crop,
			intercropped = base$species_number > 1L,
			intercrops = base$intercrops,
			intercrop_type = ifelse(base$species_number > 1L, "mixed", ifelse(base$species_number == 1L, "monocrop", "none")),
			intercrop_fraction = ifelse(is_bare, NA_real_, 1 / base$species_number),
			planting_date = sow_date,
			harvest_date = har_date,
			planting_method = ifelse(is_bare, "none", "broadcasting"),
			seed_rate = base$seed_rate,
			land_prep_method = "rotovating",
			land_prep_times = as.integer(till_times),
			land_prep_date = till_date_str,
			fertilizer_used = TRUE,
			fertilizer_date = fert_date,
			N_fertilizer = n_rate,
			irrigated = TRUE,
			irrigation_interval = irr_int,
			weeding_done = FALSE,
			yield = ifelse(is_bare, NA_real_, fm),
			yield_part = "aboveground biomass",
			yield_isfresh = TRUE,
			yield_moisture = ifelse(is_bare, NA_real_, 100 - dm_pct),
			dmy_total = dmy_tot,
			dmy_leaves = dmy_tot * leaf_frac,
			dmy_stems = dmy_tot * (1 - leaf_frac),
			leaves_moisture = 100 - ldm_pct,
			stems_moisture = 100 - sdm_pct,
			leaf_mass_fraction = leaf_frac,
			specific_leaf_area = sla,
			# Plot-level weed fresh weight (weed_biomass) and dry weight (weed_dmy) shared across component species in mixtures
			weed_biomass = w_bio$weed_biomass[m_w],
			weed_dmy = w_bio$weed_dmy[m_w]
		)
		d <- d[order(d$plot_id, d$crop), ]

		# Long table: per-species height and cover, plot-level weed and total cover-crop cover, and site-level soil layers
		ph <- r2[r2$Variable == "Plant_height_cm", ]
		l_ph <- data.frame(
			unit_code = ph$UNIT_CODE,
			date = as.character(as.Date(ph$OBS_DATE, "%d/%m/%Y")),
			plant_height = as.numeric(ph$Value)
		)
		cv <- r2[r2$Variable == "Plant_coverage_%", ]
		cv$date <- as.character(as.Date(cv$OBS_DATE, "%d/%m/%Y"))
		cv$val <- as.numeric(cv$Value)

		# Per-species ground cover
		cv_sp <- cv[grepl(sp_re, cv$UNIT_CODE), ]
		l_sp <- data.frame(
			unit_code = cv_sp$UNIT_CODE,
			date = cv_sp$date,
			ground_cover = cv_sp$val
		)
		l_crop <- merge(l_ph, l_sp, by=c("unit_code", "date"), all=TRUE)

		# Plot-level weed cover (_weed on cover-crop plots and L#_T# on bare plots) and total cover-crop cover (_Cover_crop)
		cv_w <- cv[grepl("_weed$", cv$UNIT_CODE) | grepl("^L[0-9]+_T[0-9]+$", cv$UNIT_CODE), ]
		l_w <- data.frame(
			plot_id = sub("_weed$", "", cv_w$UNIT_CODE),
			date = cv_w$date,
			weed_cover = cv_w$val
		)
		cv_cc <- cv[grepl("_Cover_crop$", cv$UNIT_CODE), ]
		l_cc <- data.frame(
			plot_id = sub("_Cover_crop$", "", cv_cc$UNIT_CODE),
			date = cv_cc$date,
			cover_crop_cover = cv_cc$val
		)
		l_plot <- merge(l_w, l_cc, by=c("plot_id", "date"), all=TRUE)
		# Attach plot-level cover observations to the first unit_code of each plot_id (avoids repeating across mixture rows)
		first_u <- d[!duplicated(d$plot_id), c("plot_id", "unit_code")]
		l_plot <- merge(l_plot, first_u, by="plot_id", all.x=TRUE)
		l_plot$plot_id <- NULL

		l_obs <- merge(l_crop, l_plot, by=c("unit_code", "date"), all=TRUE)
		l_obs$trial_id <- season
		l_obs$plot_id <- d$plot_id[match(l_obs$unit_code, d$unit_code)]

		# Site-level soil chemistry (0-15 cm and 15-30 cm)
		sr2 <- r2[grepl("^Soil_layer_", r2$UNIT_CODE), ]
		s_date <- as.character(as.Date(sr2$OBS_DATE[1], "%d/%m/%Y"))
		get_soil <- function(layer, vname) {
			as.numeric(sr2$Value[sr2$UNIT_CODE == layer & sr2$Variable == vname][1])
		}
		layers <- c("Soil_layer_0_15_cm", "Soil_layer_15_30_cm")
		s_exch <- vapply(layers, get_soil, numeric(1), vname="S_cmol_kg_dry_soil")
		s_cec <- vapply(layers, get_soil, numeric(1), vname="CEC_cmol_kg_dry_soil")
		l_soil <- data.frame(
			trial_id = season,
			unit_code = d$unit_code[1],
			plot_id = NA_character_,
			date = s_date,
			depth_top = c(0, 15),
			depth_bottom = c(15, 30),
			soil_pH = vapply(layers, get_soil, numeric(1), vname="pH_H20"),
			soil_pH_KCl = vapply(layers, get_soil, numeric(1), vname="pH_HKCL"),
			# Corg_g_kg_dry_soil -> % (/ 10); Norg_g_kg_dry_soil -> mg/kg (* 1000)
			soil_SOC = vapply(layers, get_soil, numeric(1), vname="Corg_g_kg_dry_soil") / 10,
			soil_N_total = vapply(layers, get_soil, numeric(1), vname="Norg_g_kg_dry_soil") * 1000,
			soil_N_min_potential = vapply(layers, get_soil, numeric(1), vname="Nmin_kg_ha_year"),
			soil_P = vapply(layers, get_soil, numeric(1), vname="P_mg_kg_dry_soil"),
			soil_K_exch = vapply(layers, get_soil, numeric(1), vname="K_cmol_kg_dry_soil"),
			soil_Ca_exch = vapply(layers, get_soil, numeric(1), vname="Ca_cmol_kg_dry_soil"),
			soil_Mg_exch = vapply(layers, get_soil, numeric(1), vname="Mg_cmol_kg_dry_soil"),
			soil_Na_exch = vapply(layers, get_soil, numeric(1), vname="Na_cmol_kg_dry_soil"),
			soil_CEC = s_cec,
			# S_cmol_kg_dry_soil = Ca + Mg + K + Na (sum of exchangeable bases) -> base saturation (%)
			soil_BS = 100 * s_exch / s_cec
		)

		list(d=d, l_obs=l_obs, l_soil=l_soil)
	}

	s1 <- build_season("summer", "wet", "Summer_treatment.csv", "Summer_observation.csv", "Summer_seedlot.csv", "Summer_itk.xlsx")
	s2 <- build_season("winter", "dry", "Winter_treatment.csv", "Winter_observation.csv", "Winter_seedlot.csv", "Winter_itk.xlsx")

	d <- rbind(s1$d, s2$d)
	d$record_id <- seq_len(nrow(d))

	# Map (trial_id, unit_code) to record_id for long table, then drop helper column
	key <- paste(d$trial_id, d$unit_code)
	l_obs <- rbind(s1$l_obs, s2$l_obs)
	l_obs$record_id <- d$record_id[match(paste(l_obs$trial_id, l_obs$unit_code), key)]
	l_obs$unit_code <- NULL

	l_soil <- rbind(s1$l_soil, s2$l_soil)
	l_soil$record_id <- d$record_id[match(paste(l_soil$trial_id, l_soil$unit_code), key)]
	l_soil$unit_code <- NULL

	d$unit_code <- NULL
	long <- carobiner::bindr(l_obs, l_soil)

	# Daily weather (Meteo.csv) and station coordinates
	r4 <- read.csv(ff[basename(ff) == "Meteo.csv"], sep=";", check.names=FALSE)
	pos <- gsub("[()]", "", r4$Position)
	sp <- strsplit(pos, ",")
	wth <- data.frame(
		country = "Réunion",
		location = "Saint-Pierre",
		station_name = "Bassin Plat",
		date = as.character(as.Date(r4$Date, "%d/%m/%Y")),
		prec = as.numeric(r4$PPT),
		# RAD is in J/cm2/day -> * 10 for kJ/m2/day
		srad = as.numeric(r4$RAD) * 10,
		tmin = as.numeric(r4$Tmin),
		temp = as.numeric(r4$Tmean),
		tmax = as.numeric(r4$Tmax),
		ETP = as.numeric(r4$ETP),
		longitude = as.numeric(vapply(sp, `[`, character(1), 1)),
		latitude = as.numeric(vapply(sp, `[`, character(1), 2)),
		elevation = as.numeric(vapply(sp, `[`, character(1), 3)),
		geo_from_source = TRUE
	)

	d$country <- "Réunion"
	d$location <- "Saint-Pierre"
	# Négrier et al. 2023 Methods: Bassin Plat CIRAD experimental station, Andic Cambisol (WRB)
	d$site <- "Bassin Plat"
	d$soil_type <- "Andic Cambisol"
	d$longitude <- wth$longitude[1]
	d$latitude <- wth$latitude[1]
	d$elevation <- wth$elevation[1]
	d$geo_from_source <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
