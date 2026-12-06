# R script for "carob"
# license: GPL (>=3)

## NOTES
# Clone-level summaries (not plot replicates): virus reactions (long), Yunnan late blight rAUDPC (2015, 2016), and early-bulking MTWP at 80/100/120 DAP (long, unit unstated).
# Virus and early-bulking trials are assigned to CIP-Lima (-12.078, -76.946) and late blight trials to Yunnan (25.04, 102.71) from gazetteer (geo_from_source = FALSE).
# Raw virus infection proportions (0-1) are multiplied by 100 for disease_incidence (%); passport metadata (variety names, population, parents) is joined from 13394_Material_List.xlsx.

## ISSUES
# Two Yunnan 2016 resistant clones (CIP395017.242, CIP396023.109) have slightly negative rAUDPC (-0.0033, -0.0005) in raw data (likely adjusted clone means); left as recorded.
# No calendar planting/harvest dates, yield in kg/ha, fertilizer, or irrigation reported.

## NOT PROCESSED
# Virus absorbance and infected-plant counts (resistance class and infection % kept); SLOPE and early-bulking label (derived from MTWP); DataDictionary files.

## NEW VARIABLES
# resistance_class_: virus resistance reaction class as recorded in the virus resistance sheet.
# mtwp_: marketable tuber weight at 80, 100, and 120 DAP (unit not stated).


carob_script <- function(path) {

"
Dataverse for: Evaluation of CIP advanced clones for late blight and virus resistance and early bulking

This dataset contains the evaluation of the International Potato Center (CIP) advanced clones for late blight and virus resistance and early bulking
"

	uri <- "doi:10.21223/DSRBEV"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=5, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "rAUDPC;disease_incidence;mtwp_",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "13394_Data.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="virus resistance")
	r2 <- carobiner::read.excel(f, sheet="Late blight resistance")
	r3 <- carobiner::read.excel(f, sheet="MTW at 80-100-120 d")
	fm <- ff[basename(ff) == "13394_Material_List.xlsx"]
	ml <- carobiner::read.excel(fm, sheet="Material_List", na=c("", "NA"))

	chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}
	num <- function(x) {
		x <- trimws(as.character(x))
		ok <- grepl("^-?[0-9.]+([eE][+-]?[0-9]+)?$", x)
		x[!ok] <- NA_character_
		as.numeric(x)
	}
	ml_key <- chr(ml$Accession_Number)
	ml_name <- chr(ml$Accession_Name)
	ml_pop <- chr(ml$Population)
	ml_fem <- chr(ml$Female_AcceNumb)
	ml_mal <- chr(ml$Male_AcceNumb)

	d1 <- data.frame(
		record_id = as.integer(seq_len(nrow(r1))),
		variety_code = chr(r1$ACCENUMB),
		country = "Peru",
		adm1 = "Lima",
		location = "La Molina",
		latitude = -12.078,
		longitude = -76.946,
		trial_id = "virus"
	)
	vspecs <- list(
		list("potato virus X", "PVX", "Percentage of PVX infection"),
		list("potato virus Y", "PVY", "Percentage of PVY infection"),
		list("potato leafroll virus", "PLRV", "Percentage of PLRV infection"),
		list("potato virus S", "PVS", "Percentage of PVS infection")
	)
	vlong <- do.call(rbind, lapply(seq_along(vspecs), function(i) {
		sp <- vspecs[[i]]
		cls <- trimws(as.character(r1[[sp[[2]]]]))
		cls[!nzchar(cls) | cls == "NA"] <- NA_character_
		inf <- num(r1[[sp[[3]]]])
		# Source values are proportions (0-1); convert to percentage
		if (any(!is.na(inf)) && max(inf, na.rm=TRUE) <= 1) inf <- inf * 100
		keep <- !is.na(cls) | !is.na(inf)
		if (!any(keep)) return(NULL)
		data.frame(
			record_id = d1$record_id[keep],
			order = i,
			disease = sp[[1]],
			disease_incidence = ifelse(is.na(inf[keep]), NA_character_, as.character(round(inf[keep], 2))),
			resistance_class_ = cls[keep]
		)
	}))

	d2 <- data.frame(
		record_id = as.integer(seq_len(nrow(r2)) + nrow(r1)),
		variety_code = chr(r2$ACCENUMB),
		variety = chr(r2$ACCENAME),
		variety_population = chr(r2$POPULATION),
		rAUDPC = num(r2$rAUDPC_Yunnan2015),
		country = "China",
		adm1 = "Yunnan",
		location = "Yunnan",
		latitude = 25.04,
		longitude = 102.71,
		planting_date = "2015",
		trial_id = "late_blight_2015"
	)
	d2b <- d2
	d2b$record_id <- as.integer(seq_len(nrow(r2)) + nrow(r1) + nrow(r2))
	d2b$rAUDPC <- num(r2$rAUDPC_Yunnan2016)
	d2b$planting_date <- "2016"
	d2b$trial_id <- "late_blight_2016"

	id <- as.integer(seq_len(nrow(r3)) + nrow(r1) + 2L * nrow(r2))
	d3 <- data.frame(
		record_id = id,
		variety_code = chr(r3$ACCENUMB),
		country = "Peru",
		adm1 = "Lima",
		location = "La Molina",
		latitude = -12.078,
		longitude = -76.946,
		trial_id = "early_bulking"
	)
	wts <- c("MTWP 80 days after planting", "MTWP 100 days after planting", "MTWP 120 days after planting")
	days <- c(80L, 100L, 120L)
	pieces <- lapply(seq_along(days), function(i) {
		data.frame(
			record_id = id,
			DAP = days[i],
			mtwp_ = num(r3[[wts[i]]])
		)
	})
	mlong <- do.call(rbind, pieces)
	mlong <- mlong[!is.na(mlong$mtwp_), ]
	dlong <- carobiner::bindr(vlong, mlong)

	d <- carobiner::bindr(d1, d2, d2b, d3)
	m <- match(d$variety_code, ml_key)
	d$variety[is.na(d$variety)] <- ml_name[m[is.na(d$variety)]]
	d$variety[is.na(d$variety)] <- d$variety_code[is.na(d$variety)]
	d$variety_population[is.na(d$variety_population)] <- ml_pop[m[is.na(d$variety_population)]]
	d$female_parent <- ml_fem[m]
	d$male_parent <- ml_mal[m]
	d$treatment <- d$variety
	d$crop <- "potato"
	d$geo_from_source <- FALSE
	d$is_survey <- FALSE
	d$stress <- NA_character_
	d$stress[d$trial_id != "early_bulking"] <- "disease"
	d$pathogen <- NA_character_
	d$pathogen[d$trial_id %in% c("late_blight_2015", "late_blight_2016")] <- "Phytophthora infestans"

	carobiner::write_files(path, meta, d, long=dlong)
}
