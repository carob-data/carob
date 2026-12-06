# R script for "carob"
# license: GPL (>=3)

## NOTES
# No plot area is reported, so TTWP and MTWP (kg/plot for 20 planted tubers) stay in ttwp_ and mtwp_ rather than yield (kg/ha); TTYA is empty.
# FeDW, ZnDw (mg/kg DW -> mg/g DW), and DM are accession-level mineral measurements joined from 4029_2015_Minerals.xlsx.

## ISSUES
# No plot area or fertilizer rates; yield in kg/ha cannot be computed from kg/plot (TTWP/MTWP).
# Begin_date in Minimal is Excel serial 42250 (2015-09-03), after End_date (2015-07-15); omitted as planting_date.

## NOT PROCESSED
# NTP, NPH, tuber size category weights/counts, and insect counts.
# 4029_DataDictionary_ElementDescription.xlsx, 4029_DataDictionary_UniqueIdentifier.xlsx: codebooks.

## NEW VARIABLES
# ttwp_: total tuber weight per plot (kg/plot, 20 tubers planted)
# mtwp_: marketable tuber weight per plot (kg/plot)


carob_script <- function(path) {

"
Dataset for: 100 promising diploid clones from biofortification cycle III selected and assessed in Ethiopia

Summary of selected genotypes from cycle III bio-fortified genotypes at Holetta/Ethiopia  during 2015 irrigation season. Based on Fe-Zn content 40 clones were selected, of which 5 were also comparatively high yielding
"

	uri <- "doi:10.21223/SRI1ZZ"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "ttwp_;mtwp_;yield_moisture;tuber_Fe;tuber_Zn",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	num <- function(x) {
		x <- trimws(as.character(x))
		ok <- grepl("^-?[0-9.]+$", x)
		x[!ok] <- NA_character_
		as.numeric(x)
	}
	chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}
	f1 <- ff[basename(ff) == "4029_PTYield2015_Hole_Harvesting_parameters.xlsx"]
	f2 <- ff[basename(ff) == "4029_2015_Minerals.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Yield")
	r2 <- carobiner::read.excel(f2, sheet="Minerals_2015")
	r3 <- carobiner::read.excel(f1, sheet="Material_list")
	minr <- data.frame(
		variety = chr(r2$ACCENUMB),
		tuber_Fe = num(r2$FeDW) / 1000,
		tuber_Zn = num(r2$ZnDw) / 1000,
		yield_moisture = 100 - num(r2$DM)
	)
	minr <- minr[!is.na(minr$variety) & !duplicated(minr$variety), ]
	mat <- data.frame(
		variety = chr(r3$Accession_Number),
		female_parent = chr(r3$Female_AcceNumb),
		male_parent = chr(r3$Male_AcceNumb),
		variety_population = chr(r3$Population)
	)
	mat <- mat[!is.na(mat$variety) & !duplicated(mat$variety), ]
	d <- data.frame(
		variety = chr(r1$ACCENUMB),
		treatment = chr(r1$ACCENUMB),
		block_id = chr(r1$BLOCK),
		plot_id = as.character(seq_len(nrow(r1))),
		ttwp_ = num(r1$TTWP),
		mtwp_ = num(r1$MTWP)
	)
	d <- merge(d, minr, by="variety", all.x=TRUE)
	d <- merge(d, mat, by="variety", all.x=TRUE)
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$irrigated <- TRUE
	d$harvest_date <- "2015-07-15"
	d$country <- "Ethiopia"
	d$adm1 <- "Oromiya"
	d$adm2 <- "Finifine zuria"
	d$adm3 <- "Wolmera"
	d$location <- "Holetta"
	d$elevation <- 2400
	d$latitude <- 8.88333
	d$longitude <- 38.38333
	d$geo_from_source <- TRUE
	d$trial_id <- "Holetta_2015"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d <- d[!is.na(d$variety), ]

	carobiner::write_files(path, meta, d)
}
