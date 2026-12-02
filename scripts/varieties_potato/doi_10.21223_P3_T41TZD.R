# R script for "carob"
# license: GPL (>=3)

## ISSUES
# The description says strip plot; the Installation sheet says split plot (SPRCBD), which is used.
# No fertilizer information and no harvest date.

## NEW VARIABLES
# plants_emerged_: percent of plants emerged (%).
# leaf_number_: leaves per plant at 60 days.


carob_script <- function(path) {

"
Dataset for: Replication data for: Evaluation of advanced potatoes clones for drought tolerance in arid zone in Rajasthan, India.

Eight CIP-bred potato clones (V1 = 392745.7, V2 = 392780.1, V3 = 397006.18, V4 = 399101.1, V5 = 301029.18, V6 = 380583.8, V7 = 388972.22, V8 = 391580.30) were evaluated along with two control varieties Kufri Pukhraj (early bulking) and Kufri Surya (heat tolerant). Sprouted seed tubers of 40-45 mm size were planted on 5 November 2012 at 60 x 20 cm distance in a plot size of 4.8 × 1.2 m2. The field experiment was laid out in strip plot design with two irrigation regimes: I1 = Normal Irrigation (eight irrigations) and I2 = Deficit irrigation (five irrigations) as horizontal factor and ten clones/varieties as vertical factor. Organoleptic evaluation by panels: to evaluate the appearance, taste and texture of boiled samples by clone and control variety. There were total 58 participants: 40 men and 18 women.
"

	uri <- "doi:10.21223/P3/T41TZD"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "split-plot",
		data_type = "experiment",
		treatment_vars = "variety;irrigation_number",
		response_vars = "yield;plant_height;yield_moisture",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-02",
		carob_LLM = "Claude Opus 5.5",
		carob_completion = 85,
		carob_effort = 2.0
	)

	proc <- carobiner::get_function("process_cip_lbvars", path, group)
	f <- ff[basename(ff) == "PTDrought012012_JODHPUR.xlsx"]
	fb_vars <- c("FACTOR", "NPH", "TTYNA", "PLAHE_EV1", "PPE", "LEAF_NUMBER_AT_60_DAYS", "SNPP_EV1", "TNTPL")
	d <- proc(f, addvars=fb_vars)

	plot_area <- 6
	d$treatment <- paste(d$variety, d$FACTOR)
	d$irrigation_number <- ifelse(d$FACTOR == "normal irrigation", 8L, 5L)
	d$irrigated <- TRUE
	d$yield <- d$TTYNA * 1000
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$plant_height <- d$PLAHE_EV1
	d$plants_emerged_ <- d$PPE
	d$leaf_number_ <- d$LEAF_NUMBER_AT_60_DAYS
	d$plant_density <- d$NPH / plot_area * 10000
	d$stem_density <- d$SNPP_EV1 * d$NPH / plot_area * 10000
	d$tuber_density <- d$TNTPL * d$NPH / plot_area * 10000
	d[, fb_vars] <- NULL
	d$adm1 <- carobiner::fix_name(d$adm1, "title")
	d$adm2 <- carobiner::fix_name(d$adm2, "title")
	d$location <- "Jodhpur"
	d$planting_date <- "2012-11-05"
	d$harvest_date <- as.character(NA)
	d$on_farm <- FALSE
	carobiner::write_files(path, meta, d)
}
