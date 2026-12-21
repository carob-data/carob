# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Advanced yield trial of potato clones from the CIP late blight and heat tolerant
population (LBHT cycle 2), with check varieties and parents, evaluated at San Ramon,
Junin, Peru, in 2021. Data include tuber number and weight per plot, marketable and
total tuber yield, tuber appearance, uniformity and size scores, and dry matter.
"

notes <- "
	Yields in the source are in t/ha, adjusted for plot stand (TTYA, MTYA); yield_moisture computed as 100 - DM%.
	MISSING: harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer not reported.
	Not processed: 01_data_advanced_trial_LBHTC2_SanRamon2021.xlsx: tuber appearance/uniformity/size scores, per-plot tuber counts/weights, and unadjusted yields.
"

	uri <- "doi:10.21223/BMWFX2"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		publication = NA,
		carob_contributor = "Preeti Bharti",
		carob_date = "2026-11-05",
		data_type = "experiment",
		data_organization = "CIP",
		project = NA,
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable",
		design = NA,
		carob_completion = 60,
		carob_LLM = "Claude Opus 5.5"
	)

	f <- ff[basename(ff) == "01_data_advanced_trial_LBHTC2_SanRamon2021.xlsx"]
	r <- carobiner::read.excel(f, fix_names = TRUE, sheet = "SRA21-02")

	d <- data.frame(
		plot_id = as.character(r$Plot),
		rep = as.integer(r$Rep),
		variety = r$CIPN,
		treatment = r$CIPN,
		yield = r$TTYA * 1000,
		yield_marketable = r$MTYA * 1000,
		yield_moisture = 100 - r$DM.pct
	)

	d$trial_id <- "SRA21-02"
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$planting_date <- "2021"

	d$country <- "Peru"
	d$adm1 <- "Junin"
	d$adm2 <- "Chanchamayo"
	d$location <- "San Ramon"
	d$longitude <- -75.357
	d$latitude <- -11.124
	d$geo_from_source <- FALSE

	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, notes = notes)
}
