# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Preliminary yield and agronomic data for CIMMYT elite spring wheat lines carrying the N and H chromosome segments from Leymus racemosus and the I chromosome segments from Leymus mollis.

Preliminary yield and agronomic trial data collected from 6 different trials carried out in the 2024/2025 season at CENEB Obregon field station. Trial 1,2 and 3 comprise of CIMMYT spring wheat introgression lines carrying the I chromosome from Leymus mollis while Trial 4, 5 and 6 comprise of lines carrying Leymus racemosus T3BL.3NS with BNI activity, H chromosomes also from L. racemosus, and some lines with the I chromosome from L. mollis.
"

issues <- "
	Planting and harvest dates, fertilizer and irrigation are not reported.
"

notes <- "
	Six trials with 30 entries and 2 reps at the CENEB station near Ciudad Obregón.
	Plant height and phenology were only observed in the first rep.
	The introgression (for example 'NS.3BL') is in variety_traits; Borlaug100 is the recurrent parent.
	NOT PROCESSED: 'Sheet2' of the files for trials 1 to 3 repeats the yield of the first rep.
"

	uri <- "hdl:11529/10549342"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_height;heading_days;flowering_days;maturity_days",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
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
	# the recurrent parent; its selection history is used as name in the data
	i <- d$variety_code == "WGE000007806808"
	d$variety[i] <- "BORLAUG100 F2014"
	d$variety_traits[i] <- "Recurrent parent"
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
	d$geo_source <- "LLM memory"
	d$planting_date <- "2024"
	d$harvest_date <- "2025"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
