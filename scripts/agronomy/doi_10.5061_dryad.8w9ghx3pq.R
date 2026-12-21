# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Cover crop and nitrogen rate management practices influence corn (Zea mays) NDVI and nitrogen content

Cover crops are rarely adopted in the northern Corn Belt because of short growing periods but could provide benefits when grown between wheat (Triticum aestivum L.) and corn (Zea mays L.). We evaluated corn NDVI (normalized difference vegetation index) and leaf N (at six leaf, ear leaf, 75% silk, and physiological maturity), over three growing seasons in response to factorial treatments of cover crop (annual ryegrass [Lolium perenne L. ssp. multiflorum (Lam.) Husnot], radish [Raphanus sativus L.], and no-cover control) and N rate (0X, 0.25X, 0.5X, and 1X) relative to the recommended rate based on pre-plant soil tests (157–190 kg N ha–1). Grain N was also measured in the last study year (2016) to evaluate if leaf N indicated grain N. Radish cover crop increased corn NDVI relative to the no-cover control, but annual ryegrass decreased NDVI relative to no-cover control. This response to cover crop treatment suggests that radish cover crop may improve corn nutritional status. Corn receiving 1X N rate had the slowest decrease in leaf N over the growing season, but 2016 data revealed that grain from all treatments receiving some level of N had similar N content. Root biomass was also highest in the 0.5X N rate treatment and could explain the previously reported result that 0.5X N rate results in highest corn yield. Taken together, these results suggest that half the recommended N fertilizer can be used with little effect on nutritional status of corn following spring wheat in the northern Corn belt.
"

issues <- "
	Scott et al. (2022) only reports the 3-year range (157-190 kg N/ha) for the 1x recommended side-dress N rate (referring to Johnson et al. 2021, doi:10.1002/saj2.20311, for additional details); N_fertilizer approximates side-dress UAN using the 173.5 kg N/ha midpoint multiplied by raw relative Nrate (0, 0.25, 0.5, 1) plus 3.5 kg N/ha starter (Methods writes 3.4 kg N/ha in one sentence and 3.5 kg N/ha in the next).
	Two adjacent 2013 physiological maturity ear-leaf samples have elemental analyzer errors: plot 726 (leaf_N = 0.31, leaf_C = 6.8 g/kg; both set to NA) and plot 727 (leaf_C = 831.6 g/kg; leaf_C set to NA).
"

notes <- "
	Management, dates, varieties, plot size, starter fertilizer (3.5 kg N/ha, 12 kg P/ha, 0 kg K/ha), no-till, glyphosate, and pre-cover-crop soil means (soil_P, soil_K, soil_pH_CaCl2, soil_type) are taken from Scott et al. (2022) Methods (doi:10.1002/agj2.21085).
	Long table is kept in partly-wide format (with NDVI, leaf_N, leaf_C, root_N, root_C, dmy_roots as columns; root biomass is dry mass per Methods p. 2477).
	At the 6-leaf stage, leaf_N and leaf_C represent whole aboveground shoot samples; later stages are ear leaf samples.
	Grain N/C samples in 2016 were collected at physiological maturity (2016-09-30); grain yield was reported separately in Johnson et al. (2021) and is not in this dataset.
"

	uri <- "doi:10.5061/dryad.8w9ghx3pq"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=NA,
		data_organization = "USDA-ARS",
		publication = "doi:10.1002/agj2.21085",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "cover_crop;N_fertilizer",
		response_vars = "grain_N;grain_C;NDVI", 
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-07-27",
		carob_completion = 100,	
		carob_effort = 2
	)
	

	f1 <- ff[basename(ff) == "Cons_Temporal_2016_grain_N.csv"]
	f2 <- ff[basename(ff) == "consolidated_root_data_for_analyses.csv"]
	f3 <- ff[basename(ff) == "DAS_CoNS_temporal_leaf_samples.csv"]
	f4 <- ff[basename(ff) == "DAS_ConsTemporal_NDVI.csv"]
	
	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)
	

#### process

	## 2016 only, grain C and N at physiological maturity (2016-09-30)
	d1 <- data.frame(
		plot_id = r1$plot,
		grain_C = r1$C..g.kg.,
		grain_N = r1$N..g.kg.,
		year = substr(as.character(as.Date(r1$Date, "%m/%d/%Y")), 1, 4)
	)

	## root dry biomass and C/N at two depths (0-10, 10-60cm, not using redundant 0-60), in three years
	d2 <- data.frame(
		plot_id = r2$Plot,
		root_C_0_10 = r2$RootC_0to10cm_.g.kg,
		root_C_10_60 = r2$RootC_10to60cm_.g.kg,
		root_N_0_10 = r2$RootN_0to10cm_.g.kg,
		root_N_10_60 = r2$RootN_10to60cm_.g.kg,
		dmy_roots_0_10 = r2$Roots.mass_0to10cm_kg.ha,
		dmy_roots_10_60 = r2$Roots.Mass_10to60cm_kg.ha,
		date = as.character(as.Date(r2$Date.Sample.Taken, "%m/%d/%Y")),
		growth_stage = trimws(r2$sample.timing)
	)
	d2$year <- substr(d2$date, 1, 4)

	## leaf N and C. 5 measurements per year, in three years
	d3 <- data.frame(
		plot_id = r3$plot,
		date = as.character(as.Date(r3$Date, "%m/%d/%Y")),
		DAP = as.integer(r3$DaysAfterPlanting),
		growth_stage = trimws(r3$stage),
		leaf_N = r3$N_gkg,
		leaf_C = r3$C_gkg
	)
	# failed elemental analyzer samples: plot 726 (C=6.8, N=0.31) and plot 727 (C=831.6 > 500 g/kg)
	bad_low <- !is.na(d3$leaf_C) & d3$leaf_C < 100
	d3$leaf_N[bad_low] <- NA
	d3$leaf_C[bad_low] <- NA
	d3$leaf_C[!is.na(d3$leaf_C) & d3$leaf_C > 600] <- NA
	d3$year <- substr(d3$date, 1, 4)

	## NDVI: 5-7 measurements per year in 2013, 2014, 2016
	# Methods: 3.5 kg N/ha starter + UAN side-dress at 0x, 0.25x, 0.5x, 1x of 157-190 kg N/ha (midpoint 173.5)
	d4 <- data.frame(
		plot_id = r4$Plot,
		treatment = as.character(r4$Trt),
		rep = as.integer(r4$rep),
		N_fertilizer = round(3.5 + r4$Nrate * 173.5, 2),
		fertilizer_type = ifelse(r4$Nrate > 0, "UAN; unknown", "unknown"),
		cover_crop = gsub("tillage radish", "radish", tolower(r4$CoverCrop)),
		date = as.character(as.Date(r4$date, "%m/%d/%Y")),
		DAP = as.integer(r4$DaysAfterPlanting),
		NDVI = r4$NDVI
	)
	d4$cover_crop <- gsub("annual rye", "annual ryegrass", d4$cover_crop)
	d4$year <- substr(d4$date, 1, 4)

### treatments and year combination
	d <- unique(d4[, c("plot_id", "rep", "treatment", "cover_crop", "N_fertilizer", "fertilizer_type", "year")])
	d$record_id <- seq_len(nrow(d))

	d2 <- merge(d2, d[, c("plot_id", "year", "record_id")], all.x=TRUE)
	d3 <- merge(d3, d[, c("plot_id", "year", "record_id")], all.x=TRUE)
	d4 <- merge(d4, d[, c("plot_id", "year", "record_id")], all.x=TRUE)

## d1 has one observation per variable for 2016 (wide)
	d <- merge(d, d1, by=c("plot_id", "year"), all.x=TRUE)

# reshape d2 to long
	var1 <- c("root_C_0_10", "root_C_10_60")
	var2 <- c("root_N_0_10", "root_N_10_60")
	var3 <- c("dmy_roots_0_10", "dmy_roots_10_60")
	d2 <- reshape(d2, varying = list(var1, var2, var3), v.names = c("root_C", "root_N", "dmy_roots"), timevar = "depth", times = c("00-10", "10_60"), direction = "long")
	d2$id <- NULL
	d2$depth_bottom <- as.numeric(substr(d2$depth, 4, 5))
	d2$depth_top <- as.numeric(substr(d2$depth, 1, 2))
	d2$depth <- NULL

	d4$cover_crop <- d4$N_fertilizer <- d4$fertilizer_type <- d4$treatment <- NULL

	d_long <- carobiner::bindr(d2, d3, d4)
	d_long$year <- d_long$plot_id <- d_long$rep <- NULL
	vars <- c("root_C", "root_N", "dmy_roots", "leaf_N", "leaf_C", "NDVI")
	d_long <- d_long[rowSums(!is.na(d_long[, vars])) > 0, ]

	# Methods (Scott et al. 2022, Sections 2.1-2.2)
	yr_meta <- data.frame(
		year = c("2013", "2014", "2016"),
		planting_date = c("2013-05-09", "2014-05-18", "2016-05-03"),
		harvest_date = c("2013-10-24", "2014-10-21", "2016-10-13"),
		variety = c("NK N29-T", "NK N29-T", "NK N31-H"),
		soil_type = c("Hamerly (Aeric Calciaquolls)", "Barnes (Calcic Hapludoll)", "Hamerly (Aeric Calciaquolls)"),
		soil_P = c(8, 17, 6),
		soil_K = c(306, 312, 212),
		soil_pH_CaCl2 = c(7.7, 7.34, NA_real_)
	)
	d <- merge(d, yr_meta, by="year", all.x=TRUE)

	d$is_survey <- FALSE
	d$crop <- "maize"
	d$yield_part <- "none"
	d$on_farm <- FALSE
	d$irrigated <- FALSE
	d$land_prep_method <- "none"
	d$previous_crop <- "wheat"
	d$crop_rotation <- "wheat;maize;soybean"
	d$plot_area <- 6.1 * 22.9
	d$row_spacing <- 76
	d$seed_density <- 84000
	d$P_fertilizer <- 12
	d$K_fertilizer <- 0
	d$herbicide_used <- TRUE
	d$herbicide_product <- "glyphosate"
	d$trial_id <- paste0("MN_", d$year)
	d$country <- "United States"
	d$adm1 <- "Minnesota"
	d$geo_from_source <- TRUE ## from publication (45°35' N, 95°54' W)
	d$location <- "Swan Lake Research Farm, Morris"
	d$latitude <- 45.58333
	d$longitude <- -95.9
	d$elevation <- 344

	d$year <- NULL
	d$plot_id <- as.character(d$plot_id)

	soilmeta <- data.frame(variable = "soil_P", method = "Olsen")

	carobiner::write_files(path, meta, d, long = d_long, var_meta = soilmeta, issues=issues, notes=notes)
}
