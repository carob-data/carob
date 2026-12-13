# R script for "carob"
# license: GPL (>=3)

## NOTES
# Earthworm abundance and soil physico-chemical properties after 10 years of climate-smart agriculture (CSA) at ICAR-CSSRI, Karnal, Haryana, India (Jat et al., 2022, doi:10.3390/agronomy12030658; PDF bundled).
# Site details from Methods 2.1-2.2: ICAR-CSSRI Karnal (29°42'20.7" N, 76°57'19.79" E, 243 m, geo_uncertainty = 1000 m), RCBD with 3 replicates, 20 m x 50 m plots, started 2009, sampled mid-September 2019.
# Workbook has 7 scenarios (Sc1-Sc7, 3 replicates = 21 plots; paper published 5 of 7): Sc1 CT+Flood, Sc2 CTDSR-ZTW+Flood, Sc3 ZTDSR-ZTW-ZTMb+Flood, Sc4 ZTDSR-ZTW-ZTMb+Drip, Sc5 ZTM-ZTW-ZTMb+Flood, Sc6 PBM-PBW-ZTMb+Furrow, Sc7 ZTM-ZTW-ZTMb+Drip.
# Row-by-row treatment and replicate alignment (21 rows) was verified across all 8 bulk-soil sheets: Earthworm (0-15 & 15-30 cm), BD (0-15 & 15-30 cm), ECpH (1:2 water, 0-15 cm), Total Carbon (Walkley-Black TOC %, 0-15 cm), N (alkaline KMnO4 kg/ha), P (Olsen kg/ha), K (NH4OAc kg/ha), Micro (DTPA Zn, Cu, Mn, Fe mg/kg).
# Available N, P, K (0-15 cm, kg/ha) are converted to mg/kg by / 2.24 (standard 0-15 cm furrow-slice mass).

## ISSUES
# Bulk-soil available N, P, K were converted from kg/ha to mg/kg using / 2.24; verify if plot-specific bulk density conversion is preferred.

## NEW VARIABLES
# earthworm_small: earthworms shorter than 2 cm, individuals/m2 (checked variables_soil.csv, variables_soillife.csv)
# earthworm_medium: earthworms 2 to 4 cm, individuals/m2 (checked variables_soil.csv, variables_soillife.csv)
# earthworm_large: earthworms longer than 4 cm, individuals/m2 (checked variables_soil.csv, variables_soillife.csv)
# earthworm_density: total earthworm density, individuals/m2 (checked variables_soil.csv, variables_soillife.csv)

## NOT PROCESSED
# Earthworm cast (EWC) chemical properties (cast EC, pH, TOC, N, P, K, micronutrients, enzymes): biogenic cast material rather than bulk soil.
# Infiltration only, Aggregate only (MWD), Enzyme, Penetra Fig used, and earthworm biomass blocks (mixed summary/transformed layouts).
# agronomy-12-00658.pdf: published paper used for site metadata, coordinates, methods, and units.

carob_script <- function(path) {

"
A Decade of Climate-Smart Agriculture in Major Agri-Food Systems: Earthworm Abundance and Soil Physico-Biochemical Properties

Earthworm abundance and soil properties after 10 years of climate-smart agriculture practices in a rice-wheat system.
"

	uri <- "hdl:11529/10548706"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CSSRI; CIMMYT",
		publication = "doi:10.3390/agronomy12030658",
		project = "CSISA",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "treatment",
		response_vars = "soil_bd; soil_pH; soil_EC; soil_SOC; soil_N; soil_P; soil_K; soil_Zn; soil_Cu; soil_Mn; soil_Fe; earthworm_density",
		carob_contributor = NA,
		carob_date = "2026-12-13",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Agronomy 12-0065_SK.xlsx"]

	# All 8 sheets share identical 21-row ordering (3 replicates x 7 scenarios, verified row-by-row)
	r1 <- carobiner::read.excel(f, sheet="Earthworm ", skip=4, n_max=21, col_names=FALSE, col_types="text")
	r2 <- carobiner::read.excel(f, sheet="BD", skip=2, n_max=21, col_names=FALSE, col_types="text")
	r3 <- carobiner::read.excel(f, sheet="ECpH", skip=3, n_max=21, col_names=FALSE, col_types="text")
	r4 <- carobiner::read.excel(f, sheet="N", skip=2, n_max=21, col_names=FALSE, col_types="text")
	r5 <- carobiner::read.excel(f, sheet="P", skip=2, n_max=21, col_names=FALSE, col_types="text")
	r6 <- carobiner::read.excel(f, sheet="K", skip=2, n_max=21, col_names=FALSE, col_types="text")
	r7 <- carobiner::read.excel(f, sheet="Micro", skip=3, n_max=21, col_names=FALSE, col_types="text")
	r8 <- carobiner::read.excel(f, sheet="Total Carbon", skip=3, n_max=21, col_names=FALSE, col_types="text")

	treat <- trimws(r1[[1]])
	sc <- trimws(r1[[2]])
	repn <- as.integer(r1[[3]])

	# 0-15 cm topsoil (earthworms + bulk soil physical & chemical properties)
	d1 <- data.frame(
		sample_id = paste(sc, repn, 0, 15, sep="_"),
		treatment = treat,
		rep = repn,
		depth_top = 0,
		depth_bottom = 15,
		earthworm_small = as.numeric(r1[[4]]),
		earthworm_medium = as.numeric(r1[[5]]),
		earthworm_large = as.numeric(r1[[6]]),
		earthworm_density = as.numeric(r1[[7]]),
		soil_bd = as.numeric(r2[[4]]),
		soil_EC = as.numeric(r3[[4]]),
		soil_pH = as.numeric(r3[[5]]),
		soil_SOC = as.numeric(r8[[3]]),
		# Available N, P, K reported in kg/ha for 0-15 cm; / 2.24 -> mg/kg
		soil_N = as.numeric(r4[[3]]) / 2.24,
		soil_P = as.numeric(r5[[3]]) / 2.24,
		soil_P_method = "Olsen",
		soil_K = as.numeric(r6[[3]]) / 2.24,
		soil_Zn = as.numeric(r7[[3]]),
		soil_Cu = as.numeric(r7[[5]]),
		soil_Mn = as.numeric(r7[[7]]),
		soil_Fe = as.numeric(r7[[9]])
	)

	# 15-30 cm subsoil (earthworms + bulk density)
	d2 <- data.frame(
		sample_id = paste(sc, repn, 15, 30, sep="_"),
		treatment = treat,
		rep = repn,
		depth_top = 15,
		depth_bottom = 30,
		earthworm_small = as.numeric(r1[[8]]),
		earthworm_medium = as.numeric(r1[[9]]),
		earthworm_large = as.numeric(r1[[10]]),
		earthworm_density = as.numeric(r1[[11]]),
		soil_bd = as.numeric(r2[[5]])
	)

	d <- carobiner::bindr(d1, d2)
	d$country <- "India"
	d$adm1 <- "Haryana"
	d$adm2 <- "Karnal"
	d$location <- "CSSRI, Karnal"
	# Exact coordinates from Methods 2.1: 29°42'20.7" N, 76°57'19.79" E, 243 m
	d$latitude <- 29.7058
	d$longitude <- 76.9555
	d$elevation <- 243
	d$geo_uncertainty <- 1000
	d$geo_from_source <- TRUE
	d$date <- "2019-09"
	d$soil_sample_date <- "2019-09"
	d$plot_area <- 1000
	d$plot_length <- 50
	d$plot_width <- 20
	d$trial_id <- "CSSRI_Karnal_CSA_2019"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d)
}
