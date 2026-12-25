# R script for "carob"
# license: GPL (>=3)

## REJECTED
# The late blight data (rAUDPC, Yunnan, 2015 and 2016) are the clone means of the plot data in doi_10.21223_P3_JJJQV0.
# What remains is a virus screening of 259 clones (no date or location), and tuber weight per plot without plot size.

## NEW VARIABLES
# resistance_class_: virus resistance reaction class as recorded in the virus resistance sheet.

carob_script <- function(path) {

"
Dataverse for: Evaluation of CIP advanced clones for late blight and virus resistance and early bulking

This dataset contains the evaluation of the International Potato Center (CIP) advanced clones for late blight and virus resistance and early bulking
"

issues <- "
	Two Yunnan 2016 resistant clones (CIP395017.242, CIP396023.109) have slightly negative rAUDPC (-0.0033, -0.0005) in raw data (likely adjusted clone means); left as recorded.
	No calendar planting/harvest dates, yield in kg/ha, fertilizer, or irrigation reported.
"

notes <- "
	Clone-level summaries (not plot replicates): virus reactions (long) and Yunnan late blight rAUDPC (2015, 2016).
	Virus trials are assigned to CIP-Lima (-12.078, -76.946) and late blight trials to Yunnan (25.04, 102.71) estimated..
	Raw virus infection proportions (0-1) are multiplied by 100 for disease_incidence (%); passport metadata (variety names, population, parents) is joined from 13394_Material_List.xlsx.
	Not processed: MTW at 80-100-120 d sheet (MTWP per plot without stated unit or plot area; SLOPE and early-bulking label derived from MTWP).
	Not processed: Virus absorbance and infected-plant counts (resistance class and infection % kept); DataDictionary files.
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
		response_vars = "rAUDPC;disease_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "13394_Data.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="virus resistance", na=c("", "NA", "na"))
	r2 <- carobiner::read.excel(f, sheet="Late blight resistance", na=c("", "NA", "na"))
	fm <- ff[basename(ff) == "13394_Material_List.xlsx"]
	ml <- carobiner::read.excel(fm, sheet="Material_List", na=c("", "NA", "na"))

	chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x %in% c("NA", "na")] <- NA_character_
		x
	}
	num <- function(x) as.numeric(chr(x))
	dml <- data.frame(
		variety_code = chr(ml$Accession_Number),
		ml_name = chr(ml$Accession_Name),
		ml_pop = chr(ml$Population),
		female_parent = chr(ml$Female_AcceNumb),
		male_parent = chr(ml$Male_AcceNumb)
	)
	dml <- dml[!is.na(dml$variety_code) & !duplicated(dml$variety_code), ]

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

	d <- carobiner::bindr(d1, d2, d2b)
	d <- merge(d, dml, by="variety_code", all.x=TRUE)
	d$variety[is.na(d$variety)] <- d$ml_name[is.na(d$variety)]
	d$variety[is.na(d$variety)] <- d$variety_code[is.na(d$variety)]
	d$variety_population[is.na(d$variety_population)] <- d$ml_pop[is.na(d$variety_population)]
	d$ml_name <- d$ml_pop <- NULL
	d$treatment <- d$variety
	d$crop <- "potato"
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- ifelse(d$country == "Peru", 2000, 100000)
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$stress <- "disease"
	d$pathogen <- NA_character_
	d$pathogen[d$trial_id %in% c("late_blight_2015", "late_blight_2016")] <- "Phytophthora infestans"

	carobiner::write_files(path, meta, d, long=vlong, issues = issues, notes = notes)
}
