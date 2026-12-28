# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# species_number: number of cover crop species sown in the plot (0 to 4)
# SLA: specific leaf area, cm2/g
# cover_crop_cover: ground cover of all sown species together, %
# soil_N_min_potential: potential nitrogen mineralization, kg/ha/year


carob_script <- function(path) {

"
Experimental data set of cover crop mixture and weed control in tropical summer and winter in Reunion Island.

Weed pressure is a main biotic constraint in tropical agriculture. Cover crop mixtures have increased in popularity to limit weed growth through competition for shared resources but the relation between cover crop diversity and weed suppression is still under debate. This study aimed to assess the impact of increasing cover crops diversity (one to four species) on weed control during two 4-month growing seasons (tropical summer and winter) in Reunion Island. Weed control was expressed in terms of ground cover by weeds and weed aboveground dry mass and linked to cover crop traits in the mixtures.
"

issues <- "
	Winter: seed rates in the data are those of the summer trial (species and date); not used.
	Winter: fertilizer date is 2020-06-24 in the data, but the paper says it was applied at sowing (2020-05-20).
	Winter: SLA of niger (29 to 68 cm2/g) is very low compared to the summer trial (217 to 312).
	Winter: the soil data are the same as those of the summer trial (sampled 2019-11-12); included once.
"

notes <- "
	Each record is a species in a plot; the components of a mixture share the plot_id.
	Unsown control plots have crop \"none\". Only controls with observations are included.
	Weeds of a mixture are repeated on the record of each component (weed_biomass, dmy_weeds, weed_cover).
	yield is the fresh aboveground biomass of the species. Samples were dried at 60 C for 48 hours.
	Fertilizer is from the paper: 300 kg/ha of 15-12-24 (taken as N-P2O5-K2O); the data only have 45 kg N/ha.
	Summer: 32 plant heights of jack bean are labeled as niger (GUIAB) in the jack bean rows; corrected.
	Summer: a second series of cover crop cover for plot L6_P5 is a copy of the cover of niger; removed.
	Winter: leaf dry matter content of niger is a fraction, not a percentage; multiplied by 100.

	NOT PROCESSED: NEARPLOT.csv, Summer_design.csv, Winter_design.csv (plot positions); soil C/N and sum of cations.
"

	uri <- "doi:10.18167/DVN1/WPGRAM"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.25518/1780-4507.20220",
		project = "Siaam",
		design = "completely randomized; 3 repetitions (4 for the 4-species mixture)",
		data_type = "experiment",
		treatment_vars = "crop;intercrops;species_number",
		response_vars = "yield;dmy_total;dmy_leaves;dmy_stems;dmy_weeds;ground_cover;weed_cover;plant_height",
		carob_LLM = "Claude Opus 5.6",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f1s <- ff[basename(ff) == "Summer_treatment.csv"]
	f1w <- ff[basename(ff) == "Winter_treatment.csv"]
	f2s <- ff[basename(ff) == "Summer_observation.csv"]
	f2w <- ff[basename(ff) == "Winter_observation.csv"]
	f3s <- ff[basename(ff) == "Summer_seedlot.csv"]
	f3w <- ff[basename(ff) == "Winter_seedlot.csv"]
	f4 <- ff[basename(ff) == "Summer_itk.xlsx"]
	f5 <- ff[basename(ff) == "Meteo.csv"]

	r1s <- read.csv2(f1s, dec=".")
	r1w <- read.csv2(f1w, dec=".")
	r2s <- read.csv2(f2s, dec=".")
	r2w <- read.csv2(f2w, dec=".")
	r3s <- read.csv2(f3s, dec=".")
	r3w <- read.csv2(f3w, dec=".")
	r4 <- carobiner::read.excel(f4, col_types="text")
	r5 <- read.csv2(f5, dec=".")

	## corrections
	# the heights of jack bean are consecutive rows, 22 plots x 5 dates
	height <- which(r2s$Variable == "Plant_height_cm" & grepl("CNAEN", r2s$UNIT_CODE))
	height <- min(height):max(height)
	r2s$UNIT_CODE[height] <- gsub("GUIAB", "CNAEN", r2s$UNIT_CODE[height])
	i <- r2s$UNIT_CODE == "L6_P5_Cover_crop" & duplicated(r2s[, c("UNIT_CODE", "OBS_DATE", "Variable")])
	r2s <- r2s[!i, ]
	i <- r2w$Variable == "Leaves_sample_dry_matter_content_%" & grepl("GUIAB", r2w$UNIT_CODE)
	r2w$Value[i] <- r2w$Value[i] * 100

	r1 <- rbind(data.frame(trial_id="summer", r1s), data.frame(trial_id="winter", r1w))
	r2 <- rbind(data.frame(trial_id="summer", r2s), data.frame(trial_id="winter", r2w))
	r3 <- rbind(data.frame(trial_id="summer", r3s), data.frame(trial_id="winter", r3w))
	r2$date <- as.character(as.Date(r2$OBS_DATE, "%d/%m/%Y"))
	r2$plot_id <- gsub("^(L[0-9]+_[PT][0-9]+).*", "\\1", r2$UNIT_CODE)

	species <- data.frame(
		lot_code = c("GUIAB", "PHSAU", "CNAEN", "PESGL", "AVESG", "BRSCA", "VICVI"),
		crop = c("niger", "mung bean", "jack bean", "pearl millet", "black oats", "carinata", "hairy vetch")
	)

	## d1: plots and treatments
	d1 <- r1[r1$factor == "nb_cc_species", ]
	d1 <- data.frame(
		trial_id = d1$trial_id,
		plot_id = d1$unit_code,
		species_number = as.integer(gsub("sp", "", d1$factor_level))
	)
	mix <- r1[r1$factor == "cc_mixture", c("trial_id", "unit_code", "factor_level")]
	names(mix) <- c("trial_id", "plot_id", "treatment")
	d1 <- merge(d1, mix, by=c("trial_id", "plot_id"), all.x=TRUE)
	d1$treatment[d1$species_number == 0] <- "control"
	d1 <- merge(d1, unique(r2[, c("trial_id", "plot_id")]), by=c("trial_id", "plot_id"))
	d1$row <- as.integer(gsub("^L|_.*", "", d1$plot_id))
	d1 <- d1[order(d1$trial_id, d1$treatment, d1$row, d1$plot_id), ]
	d1$rep <- as.integer(ave(d1$row, d1$trial_id, d1$treatment, FUN=seq_along))
	d1$row <- NULL

	## d2: species in each plot
	d2 <- merge(r3, species, by="lot_code")
	d2 <- data.frame(
		trial_id = d2$trial_id,
		plot_id = gsub("_[A-Z]*$", "", d2$unit_code),
		unit = d2$unit_code,
		crop = d2$crop
	)
	partner <- merge(d2, d2, by=c("trial_id", "plot_id"))
	partner <- partner[partner$crop.x != partner$crop.y, ]
	partner <- partner[order(partner$crop.y), ]
	partner <- aggregate(crop.y ~ trial_id + unit.x, data=partner, FUN=paste, collapse=";")
	names(partner) <- c("trial_id", "unit", "intercrops")
	d2 <- merge(d2, partner, by=c("trial_id", "unit"), all.x=TRUE)

	d <- merge(d1, d2, by=c("trial_id", "plot_id"), all.x=TRUE)
	control <- d$species_number == 0
	d$crop[control] <- "none"
	d$unit[control] <- d$plot_id[control]
	d$intercrops[is.na(d$intercrops)] <- "none"
	d$intercropped <- d$species_number > 1
	d$intercrop_type <- ifelse(d$intercropped, "mixed", "none")
	d$intercrop_fraction <- ifelse(control, NA, 1 / d$species_number)

	## d3: biomass
	v <- c("Aboveground_fresh_mass_kg_m2", "Aboveground_sample_dry_matter_content_%", "Leaves_to_aboveground_dry_mass_fraction_sample", "Leaves_sample_dry_matter_content_%", "Stem_sample_dry_matter_content_%", "Specific_leaf_area_cm2_g")
	b <- r2[r2$Variable %in% v, c("trial_id", "plot_id", "UNIT_CODE", "Variable", "Value")]
	b <- reshape(b, direction="wide", idvar=c("trial_id", "plot_id", "UNIT_CODE"), timevar="Variable")
	names(b) <- c("trial_id", "plot_id", "unit", c("fresh", "dm", "leaf_fraction", "leaf_dm", "stem_dm", "SLA")[match(gsub("^Value\\.", "", names(b)[-c(1:3)]), v)])
	b$fresh <- b$fresh * 10000    # kg/m2 to kg/ha
	b$dry <- b$fresh * b$dm / 100

	weeds <- grepl("_weed$|_T[0-9]+$", b$unit)
	d3 <- data.frame(
		b[!weeds, c("trial_id", "unit", "SLA")],
		yield = b$fresh[!weeds],
		yield_moisture = 100 - b$dm[!weeds],
		dmy_total = b$dry[!weeds],
		dmy_leaves = (b$dry * b$leaf_fraction)[!weeds],
		dmy_stems = (b$dry * (1 - b$leaf_fraction))[!weeds],
		leaves_moisture = 100 - b$leaf_dm[!weeds],
		stems_moisture = 100 - b$stem_dm[!weeds]
	)
	d4 <- data.frame(
		b[weeds, c("trial_id", "plot_id")],
		weed_biomass = b$fresh[weeds],
		dmy_weeds = b$dry[weeds]
	)
	d <- merge(d, d3, by=c("trial_id", "unit"), all.x=TRUE)
	d <- merge(d, d4, by=c("trial_id", "plot_id"), all.x=TRUE)
	d$yield_part <- ifelse(d$crop == "none", "none", "aboveground biomass")

	## seed rate, summer only
	seed <- r4[r4$Variable == "Seed_sowing_density_kgha", ]
	seed <- data.frame(trial_id="summer", unit=seed$unit_code, seed_rate=as.numeric(seed$Value))
	d <- merge(d, seed, by=c("trial_id", "unit"), all.x=TRUE)

	## management, from Summer_itk.xlsx, Winter_itk.xlsx, and the paper
	d <- merge(d, data.frame(
		trial_id = c("summer", "winter"),
		season = c("summer", "winter"),
		planting_date = c("2019-11-12", "2020-05-20"),
		harvest_date = c("2020-03-03", "2020-09-04"),
		land_prep_date = c("2019-10-15;2019-11-04", "2020-05-18"),
		land_prep_times = c(2L, 1L),
		fertilizer_date = c("2019-11-12", "2020-06-24")
	), by="trial_id")
	d$planting_date[d$crop == "none"] <- NA
	d$planting_method <- ifelse(d$crop == "none", "none", "broadcasting")
	d$land_prep_method <- "rotovating"
	d$fertilizer_used <- TRUE
	d$fertilizer_type <- "NPK"
	d$fertilizer_amount <- 300
	d$N_fertilizer <- 300 * 0.15
	d$P_fertilizer <- 300 * 0.12 / 2.29
	d$K_fertilizer <- 300 * 0.24 / 1.2051
	d$irrigated <- TRUE
	d$irrigation_interval <- 3
	d$weeding_done <- FALSE
	d$plot_length <- ifelse(d$crop == "none", 2, 4)
	d$plot_width <- ifelse(d$crop == "none", 1.5, 2)
	d$plot_area <- d$plot_length * d$plot_width

	# Position in Meteo.csv
	d$country <- "Réunion"
	d$location <- "Bassin Plat"
	d$longitude <- 55.49091
	d$latitude <- -21.32292
	d$elevation <- 152
	d$geo_from_source <- TRUE
	d$soil_type <- "Andic Cambisol"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)

	## long table: height and cover
	id <- d[, c("record_id", "trial_id", "plot_id", "unit")]
	h <- r2[r2$Variable == "Plant_height_cm", ]
	h <- data.frame(trial_id=h$trial_id, unit=h$UNIT_CODE, date=h$date, plant_height=h$Value)
	cv <- r2[r2$Variable == "Plant_coverage_%", ]
	s <- cv[!grepl("_weed$|_Cover_crop$|_T[0-9]+$", cv$UNIT_CODE), ]
	s <- data.frame(trial_id=s$trial_id, unit=s$UNIT_CODE, date=s$date, ground_cover=s$Value)
	w <- cv[grepl("_weed$|_T[0-9]+$", cv$UNIT_CODE), ]
	w <- data.frame(trial_id=w$trial_id, plot_id=w$plot_id, date=w$date, weed_cover=w$Value)
	a <- cv[grepl("_Cover_crop$", cv$UNIT_CODE), ]
	a <- data.frame(trial_id=a$trial_id, plot_id=a$plot_id, date=a$date, cover_crop_cover=a$Value)
	w <- merge(w, a, by=c("trial_id", "plot_id", "date"), all=TRUE)

	long1 <- merge(h, s, by=c("trial_id", "unit", "date"), all=TRUE)
	long1 <- merge(id, long1, by=c("trial_id", "unit"))
	long2 <- merge(id, w, by=c("trial_id", "plot_id"))
	long <- merge(long1, long2, by=c("trial_id", "plot_id", "unit", "record_id", "date"), all=TRUE)
	long$unit <- d$unit <- NULL

	## soil, sampled once for the site
	soil <- r2[grepl("^Soil_layer", r2$UNIT_CODE) & r2$trial_id == "summer", c("UNIT_CODE", "Variable", "Value")]
	soil <- reshape(soil, direction="wide", idvar="UNIT_CODE", timevar="Variable")
	soil <- data.frame(
		trial_id = "summer",
		date = "2019-11-12",
		depth_top = c(Soil_layer_0_15_cm=0, Soil_layer_15_30_cm=15)[soil$UNIT_CODE],
		depth_bottom = c(Soil_layer_0_15_cm=15, Soil_layer_15_30_cm=30)[soil$UNIT_CODE],
		soil_pH = soil$Value.pH_H20,
		soil_pH_KCl = soil$Value.pH_HKCL,
		soil_SOC = soil$Value.Corg_g_kg_dry_soil / 10,
		soil_N_total = soil$Value.Norg_g_kg_dry_soil * 1000,
		soil_N_min_potential = soil$Value.Nmin_kg_ha_year,
		soil_P = soil$Value.P_mg_kg_dry_soil,
		soil_K_exch = soil$Value.K_cmol_kg_dry_soil,
		soil_Ca_exch = soil$Value.Ca_cmol_kg_dry_soil,
		soil_Mg_exch = soil$Value.Mg_cmol_kg_dry_soil,
		soil_Na_exch = soil$Value.Na_cmol_kg_dry_soil,
		soil_CEC = soil$Value.CEC_cmol_kg_dry_soil,
		soil_BS = 100 * soil$Value.S_cmol_kg_dry_soil / soil$Value.CEC_cmol_kg_dry_soil
	)
	long <- carobiner::bindr(long, soil)

	## weather
	wth <- data.frame(
		country = "Réunion",
		location = "Bassin Plat",
		station_name = "Bassin Plat",
		longitude = 55.49091,
		latitude = -21.32292,
		elevation = 152,
		geo_from_source = TRUE,
		date = as.character(as.Date(r5$Date, "%d/%m/%Y")),
		prec = r5$PPT,
		srad = r5$RAD * 10,      # J/cm2 to kJ/m2
		tmin = r5$Tmin,
		temp = r5$Tmean,
		tmax = r5$Tmax,
		ETP = r5$ETP
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
