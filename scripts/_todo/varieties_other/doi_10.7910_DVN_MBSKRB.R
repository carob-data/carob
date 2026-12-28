# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# maturity_group: maturity group of the genotypes in a trial (early, late)
# drought_onset: start of the drought treatment (days after sowing)
# root_length_density: root length per volume of soil (cm/cm3)
# fine_roots: root length in fine roots (% of the total root length)


carob_script <- function(path) {

"
Physiological mechanisms contributing to the QTL qDTY3.2 effects on improved performance of rice Moroberekan x Swarna BC2F3:4 lines under drought

Traditional rice (Oryza sativa) varieties are valuable resources for the improvement of drought resistance.
qDTY3.2 is a drought-yield quantitative trait locus that was identified in a population derived from the traditional variety
Moroberekan and the drought-susceptible variety Swarna. In this study, our aim was to characterize the physiological
mechanisms associated with qDTY3.2. Our approach was to phenotype fifteen BC2F3:4 lines for shoot and root drought
resistance-related traits as compared to Swarna in the field under well-watered and drought stress conditions. Four
BC2F3:4 lines contrasting for yield under drought were selected for detailed characterization of shoot morphology,
water use related traits, flowering time and root system architecture in the field as well as in controlled environments
(lysimeters in a greenhouse, and gel imaging platform in a growth chamber).
"

issues <- "
	The paper gives basal fertilizer as 40-40-40 NPK; P and K are taken as P2O5 and K2O.
"

notes <- "
	Moroberekan x Swarna lines in seven season and maturity-group trials at IRRI, 2013DS to 2015DS.
	Trial means of yield are equal to those in table 1 of the paper.
	The replicate is the order of the plots of a line within a trial (blocks do not overlap).
	Sowing month is from the paper: mid-December for the dry season, June for the wet season.
	2014WS plot 40 under drought: shoot dry weight of 9575 g/m2 is not possible and is set to NA.
	Harvest index is grain / (grain + straw), as in the paper; the HI sheet uses grain / straw.
	Root length per core and the percentage of deep roots follow from root length density and are not included.
	Missing: exact sowing, transplanting and harvest dates; dates of the canopy temperature.
	NOT PROCESSED: sheets with derived reductions (%); greenhouse and growth-chamber data are not in the dataset.
"

	uri <- "doi:10.7910/DVN/MBSKRB"
	group <- "varieties_other"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI;ICRISAT;DUKE",
		publication = "doi:10.1186/s12284-018-0234-1",
		project = "STRASA",
		design = "RCBD; 4 replications",
		data_type = "experiment",
		treatment_vars = "variety;stress",
		response_vars = "yield;dmy_residue;flowering_days",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "MoroxSwarna_RawData_All.xlsx"]
	r <- carobiner::read.excel(f, sheet="All")

	d <- data.frame(
		season_code = r$Season,
		trial_id = paste0(r$Season, "_", r$Trt),
		plot_id = as.character(r$Plot),
		variety = trimws(r$Designation, whitespace="[\\h\\v]"),
		treatment = r$Trt,
		stress = ifelse(r$Trt == "S", "drought", "none"),
		yield = r$GY,
		tiller_number = r$Tiller,
		canopy_temperature = r$CT,
		flowering_days = r$DTF,
		dmy_residue = r$SDW * 10
	)
	d$record_id <- 1:nrow(d)
	d$dmy_residue[which(d$dmy_residue > 50000)] <- NA
	d$harvest_index <- 100 * d$yield / (d$yield + d$dmy_residue)
	d$rep <- as.integer(ave(r$Plot, d$trial_id, d$variety, FUN=rank))

	trials <- data.frame(
		season_code = c("13DS", "13WS (E)", "13WS (L)", "14DS (E)", "14DS (L)", "14WS", "15DS"),
		season = c("dry", "wet", "wet", "dry", "dry", "wet", "dry"),
		maturity_group = c(NA, "early", "late", "early", "late", NA, NA),
		planting_date = c("2012-12", "2013-06", "2013-06", "2013-12", "2013-12", "2014-06", "2014-12"),
		drought_onset = c(75, 47, 75, 60, 70, 51, 70)
	)
	d <- merge(d, trials, by="season_code", all.x=TRUE)
	d$season_code <- NULL
	d$drought_onset[d$stress == "none"] <- NA

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$flooded <- d$stress == "none"
	d$planting_method <- "transplanting"
	d$transplanting_days <- 21
	d$land_prep_method <- "puddled"
	d$row_spacing <- 25
	d$plant_spacing <- 20
	d$sampled_plot_area <- 1.5

	# 40-40-40 kg/ha N-P2O5-K2O before transplanting and 40 kg N/ha as ammonium sulfate (21% N, 24% S)
	d$N_fertilizer <- 80
	d$N_splits <- 2L
	d$P_fertilizer <- 40 / 2.29
	d$K_fertilizer <- 40 / 1.2051
	d$S_fertilizer <- 40 / 0.21 * 0.24
	d$fertilizer_type <- "NPK;DAS"

	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$adm2 <- "Los Baños"
	d$location <- "IRRI, Los Banos"
	# from the paper: 14°11'N, 121°15'E
	d$latitude <- 14.1833
	d$longitude <- 121.25
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 2000

	dlong <- data.frame(
		record_id = 1:nrow(r),
		depth_top = rep(c(0, 30), each=nrow(r)),
		depth_bottom = rep(c(30, 60), each=nrow(r)),
		root_length_density = c(r$RLD_0_30, r$RLD_30_60),
		fine_roots = c(r$Fine_0_30, r$Fine_30_60)
	)
	dlong <- dlong[!is.na(dlong$root_length_density) | !is.na(dlong$fine_roots), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
