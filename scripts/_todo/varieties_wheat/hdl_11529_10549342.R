# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Preliminary yield and agronomic data for CIMMYT elite spring wheat lines carrying the N and H chromosome segments from Leymus racemosus and the I chromosome segments from Leymus mollis.

Preliminary yield and agronomic trial data collected from 6 different trials carried out in the 2024/2025 season at CENEB Obregon field station.
"

	issues <- "
	Agronomic traits (plant height, heading, flowering, maturity) were recorded on Rep 1 only (NA on Rep 2).
	Exact sowing and harvest dates, irrigation, and fertilizer rates are not reported in the workbooks (planting_date set to \"2024\").
	"

	notes <- "
	Six preliminary yield trials of CIMMYT elite spring wheat lines with Leymus racemosus (N, H) and Leymus mollis (I) chromosome introgressions at CENEB Obregón, Sonora, Mexico (2024-25 season; 60 plots per experiment = 360 plots).
	Coordinates (27.371 N, -109.930 E, geo_uncertainty = 1000 m) are for the CENEB Obregón research station (geo_from_source = FALSE).
	Yield is in kg/ha across all 6 files (EXP 4 header says \"Yield in kg\" and EXP 5 has typo \"Yied kg/ha\", both verified on the same ~2000-5000 kg/ha scale).
	Chromosome translocation code (IL, NS.3BL, 7BS.HL, RL.5BL, 5Lr#1S.5BL, Recurrent parent) is stored in variety_traits; plant height is cm; heading, flowering, and maturity are days after sowing (recorded on Rep 1 only).
	Missing: yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date: not reported in the workbooks.
	Not processed: Sheet2 in EXP 1-3: 30-row Rep 1 subset duplicating Sheet1 Yield under column PESO.
	"

	uri <- "hdl:11529/10549342"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "Leymus introgression lines, CENEB 2024-25",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_height;heading_days;flowering_days;maturity_days",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "EXP 1 Y24-25.xlsx"]
	f2 <- ff[basename(ff) == "EXP 2 Y24-25.xlsx"]
	f3 <- ff[basename(ff) == "EXP 3 Y24-25.xlsx"]
	f4 <- ff[basename(ff) == "EXP 4 Y24-25.xlsx"]
	f5 <- ff[basename(ff) == "EXP 5 Y24-25.xlsx"]
	f6 <- ff[basename(ff) == "EXP 6 Y24-25.xlsx"]

	# EXP 1 header is on row 7 (skip=6); EXP 2-6 headers are on row 6 (skip=5)
	r1 <- carobiner::read.excel(f1, sheet="Sheet1", skip=6, col_types="text", fix_names=TRUE)
	r2 <- carobiner::read.excel(f2, sheet="Sheet1", skip=5, col_types="text", fix_names=TRUE)
	r3 <- carobiner::read.excel(f3, sheet="Sheet1", skip=5, col_types="text", fix_names=TRUE)
	r4 <- carobiner::read.excel(f4, sheet="Sheet1", skip=5, col_types="text", fix_names=TRUE)
	r5 <- carobiner::read.excel(f5, sheet="Sheet1", skip=5, col_types="text", fix_names=TRUE)
	r6 <- carobiner::read.excel(f6, sheet="Sheet1", skip=5, col_types="text", fix_names=TRUE)

	# All 6 sheets share the same 12-column order despite minor header spelling differences (e.g. "Yied kg/ha" in EXP 5)
	fmt_exp <- function(r, tid) {
		data.frame(
			trial_id = tid,
			plot_id = trimws(r[[1]]),
			variety_pedigree = trimws(r[[2]]),
			variety = trimws(r[[3]]),
			variety_code = trimws(r[[4]]),
			variety_traits = trimws(r[[6]]),
			rep = as.integer(r[[7]]),
			yield = as.numeric(r[[8]]),
			plant_height = as.numeric(r[[9]]),
			heading_days = as.numeric(r[[10]]),
			flowering_days = as.numeric(r[[11]]),
			maturity_days = as.numeric(r[[12]])
		)
	}

	d1 <- fmt_exp(r1, "EXP10025604-001")
	d2 <- fmt_exp(r2, "EXP10025735-001")
	d3 <- fmt_exp(r3, "EXP10025801-001")
	d4 <- fmt_exp(r4, "EXP10025837-001")
	d5 <- fmt_exp(r5, "EXP10026000-001")
	d6 <- fmt_exp(r6, "EXP10026033-001")

	d <- rbind(d1, d2, d3, d4, d5, d6)
	d <- d[!is.na(d$variety) & nzchar(d$variety), ]
	d$treatment <- d$variety
	d$crop <- "wheat"
	d$variety_type <- "spring"
	d$yield_part <- "grain"
	d$country <- "Mexico"
	d$adm1 <- "Sonora"
	d$location <- "Obregón"
	d$site <- "CENEB"
	# CENEB Obregón station coordinates
	d$latitude <- 27.371
	d$longitude <- -109.930
	d$geo_uncertainty <- 1000
	d$geo_from_source <- FALSE
	d$planting_date <- "2024"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
