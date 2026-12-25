# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_regime: when irrigation was withheld (optimal, or early-, mid- or late-season drought).
# irrigation_stop: days after planting at which irrigation was stopped (days).
# irrigation_resume: days after planting at which irrigation was resumed (days).

carob_script <- function(path) {

"
Dataset for: Remote sensing and agronomic data for drought trials evaluated at Umbeluzi Research Station in 2019 (1st experiment).

The trial had 24 clones. Check clones were 199062.1, Nhacoongo 1, Caromex, Xiadlaxakau, TIS2534, Irene and Xitsekele. The remaining 17 are parents from Gurue and Umbeluzi. The trials were planted at Umbeluzi from 20 to 23 December 2018. Each plot was 25m2. In this trial, there were 5 treatments namely, (i) optimum irrigation & fertilizer (ii) optimum irrigation (iii) early season drought (iv) mid-season drought & (v) late season drought. The treatments are defined as follows;  (i)	Irrigation + fertilizer – no water stress and fertilizer (NPK) applied at 35 days after planting in the treatment. (irrigation to water holding capacity of the soil)  (ii)	Irrigation – no water stress in the treatment (irrigation to water holding capacity of the soil)  (iii)	Early season drought – water withheld at 40 days after planting for 15 days. Drought intensity targetted is moderate to severe (40 to 70 % stress). Irrigation resumed at 50 to 56 days after planting.    (iv)	Mid-season drought – water withheld at 65 days after planting for 15 days. Drought intensity targetted is moderate to severe (40 to 70 % stress). Irrigation resumed at 80 to 86 days after planting.  (v)	Terminal drought - water withheld at 120 days after planting. No irrigation applied thereafter. Drought intensity targetted is moderate to severe (40 to 70 % stress). 

Experimental design: row column design (6 rows x 8 columns per each treatment), 2 replications per treatment. Soil analysis done for each field. The trial was mainly supported by irrigation.
"

issues <- "
	There is no yield in the files, only drone measurements on two dates.
	The paper is not accessible; it may have yield as model estimates per variety.
	Late drought began 110 days after planting in the codebook, but 120 in the description.
	Fertilizer was 10-20-10; it is assumed that P and K are given as P2O5 and K2O.
	Plots are 25 m2 in the description; 5 rows of 17 plants cover 23 m2.
"

notes <- "
	Treatments and fertilizer rate are from the codebook; plots without fertilizer have zero.
	The rate is 0.6 kg of 10-20-10 per 25 m2 plot, 35 days after planting.
	Fertilized and unfertilized plots with optimal irrigation are two separate treatments.
	Each variety occurs once in plots 1 to 24 and once in 25 to 48: replicates 1 and 2.
	Planting was from 20 to 23 December 2018; the flight dates count from December 22.
	Coordinates are the image center in the image description file.
	Clones that are not checks are parents, according to the description.
	MISSING: yield, harvest_date, irrigation amounts.
	NOT PROCESSED: standard deviations within plots, and other image information.
"

	uri <- "doi:10.21223/WJWMZB"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = "doi:10.1111/jac.12565",
		project = NA,
		design = "row-column (6 x 8) per irrigation treatment, 2 replicates",
		data_type = "experiment",
		treatment_vars = "variety;irrigation_regime;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "canopy_temperature;NDVI;NDVI_green;chlorophyll_index;ground_cover",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Umbeluzi_2019_Moz1.xlsx"]
	f2 <- ff[basename(ff) == "Image_description_Moz1.xlsx"]

	# the header takes one row in the first sheet and two rows in the second
	r1 <- carobiner::read.excel.hdr(f1, sheet="190319", skip=1, hdr=1, fix_names=TRUE)
	r2 <- carobiner::read.excel.hdr(f1, sheet="150619", skip=2, hdr=1, fix_names=TRUE)
	r3 <- carobiner::read.excel(f2, fix_names=TRUE)

	flight1 <- data.frame(
		trial = r1$Trial,
		plot = r1$Plot,
		variety = r1$Genotype,
		date = "2019-03-19",
		DAP = 87L,
		canopy_temperature = r1$Canopy.Temperature.C._mean,
		NDVI = r1$NDVI_mean,
		NDVI_green = r1$NDVIGreen_mean,
		chlorophyll_index = r1$CI_mean,
		ground_cover = r1$Coberture_.pct
	)
	flight2 <- data.frame(
		trial = r2$Trial,
		plot = r2$Plot,
		variety = r2$Genotype,
		date = "2019-06-15",
		DAP = 175L,
		canopy_temperature = r2$Canopy.Temperature.C.__mean,
		NDVI = r2$NDVI__mean,
		NDVI_green = r2$NDVIgreen__mean,
		chlorophyll_index = r2$CI__mean,
		ground_cover = r2$Coberture_.pct
	)
	dlong <- rbind(flight1, flight2)

	treatments <- data.frame(
		trial = c("Optimum Irrigation & Fertilizer", "Optimum Irrigation", "Early-season drought", "Mid-season drought", "Late-season drought"),
		treatment = c("OI+F", "OI", "ESD", "MSD", "LSD"),
		stress = c("none", "none", "drought", "drought", "drought"),
		irrigation_regime = c("optimal", "optimal", "early-season drought", "mid-season drought", "late-season drought"),
		irrigation_stop = c(NA, NA, 40, 65, 110),
		irrigation_resume = c(NA, NA, 56, 80, NA)
	)

	d <- flight1[, c("trial", "plot", "variety")]
	d <- merge(d, treatments, by="trial", all.x=TRUE)
	d <- d[order(d$treatment, d$plot), ]
	d$record_id <- 1:nrow(d)

	dlong <- merge(d[, c("trial", "plot", "record_id")], dlong, by=c("trial", "plot"))
	dlong$trial <- dlong$plot <- dlong$variety <- NULL

	d$trial_id <- "Umbeluzi_2019_A"
	d$plot_id <- paste(d$treatment, d$plot, sep="_")
	d$rep <- ifelse(d$plot <= 24, 1L, 2L)
	d$trial <- d$plot <- NULL

	d$crop <- "sweetpotato"
	d$yield_part <- "roots"
	d$variety <- gsub("Musg", "MUSG", d$variety)
	checks <- c("199062.1", "Nhacoongo 1", "Caromex", "Xiadlaxakau", "TIS2534", "Irene", "Xitsekele")
	d$variety_traits <- ifelse(d$variety %in% checks, "check", "parent")

	d$country <- "Mozambique"
	d$adm1 <- "Maputo"
	d$adm2 <- "Boane"
	d$location <- "Umbeluzi Research Station"
	d$longitude <- r3$Lon[1]
	d$latitude <- r3$Lat[1]
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 200
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	d$planting_date <- "2018-12-22"
	d$row_spacing <- 90
	d$plant_spacing <- 30
	d$plant_density <- 10000 / (0.9 * 0.3)
	d$plot_area <- 25
	d$irrigated <- TRUE

	# 10-20-10 (N-P2O5-K2O)
	fertilizer <- ifelse(d$treatment == "OI+F", 0.6 / 25 * 10000, 0)
	d$fertilizer_type <- ifelse(fertilizer > 0, "NPK", "none")
	d$fertilizer_amount <- fertilizer
	d$fertilizer_dap <- ifelse(fertilizer > 0, "35", NA)
	d$N_fertilizer <- fertilizer * 0.10
	d$P_fertilizer <- fertilizer * 0.20 / 2.29
	d$K_fertilizer <- fertilizer * 0.10 / 1.2051

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
