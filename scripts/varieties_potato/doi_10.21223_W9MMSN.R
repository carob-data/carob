# R script for "carob"
# license: GPL (>=3)

## NOTES
# Minerals are read from 01_Fieldbook_TMIN200312_MUQUI_Varieties.txt (17 rows; mg/kg DW -> mg/g DW) and Vitamin C from TVIT200312_MUQUI_Varieties.xls (18 rows, including Desiree rep 3).
# Fresh-weight mineral columns (mg/100g FW) are omitted because they equal DW * DM / 1000; below-detection "<" values are set to 0.

## ISSUES
# No yield, plot size, fertilizer, or irrigation information; Desiree rep 3 lacks mineral measurements (Vitamin C and DM only).
# The description says five varieties but lists six, and the data have six.
# One below-detection Mo value (< 0.1 mg/kg) is stored as 0 (below terminag tuber_Mo min 5e-05 mg/g).

## NOT PROCESSED
# TMIN200312_MUQUI_Varieties.xls: same 17 mineral rows as 01_Fieldbook; Minimal/Identification/Installation sheets supplied coordinates, elevation, and dates.
# 03_Material_list.txt (duplicate of variety names/codes in fieldbook); 04_Datadictionary.txt (codebook).

carob_script <- function(path) {

"
Data set for: Analysis of Minerals and Vitamin C in Varieties of potato in Muqui, Junin

Mineral and vitamin C assessments were conducted on five potato varieties: Canchan-INIA, Amarilis-INIA, REICHE, UNICA, Desiree, and Atlantic, all planted in Muqui, Jauja - Junin. The analysis methodology involved the use of chemical spectrophotometry. The samples were carried out on raw samples with peel, based on a dry weight basis with three replications following a Completely Randomized Design (CRD) during the year 2004.
"

	uri <- "doi:10.21223/W9MMSN"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "CRD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn;vitamin_C",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-11",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 100,
		carob_effort = 1
	)

	f1 <- ff[basename(ff) == "01_Fieldbook_TMIN200312_MUQUI_Varieties.txt"]
	f2 <- ff[basename(ff) == "TVIT200312_MUQUI_Varieties.xls"]
	r1 <- utils::read.delim(f1, fileEncoding="latin1", check.names=FALSE)
	names(r1) <- trimws(names(r1))
	r2 <- as.data.frame(carobiner::read.excel(f2, sheet="VitaminC", skip=5))
	names(r2) <- trimws(names(r2))

	pick <- function(df, pattern) {
		i <- grep(pattern, names(df))[1]
		if (is.na(i)) stop("column not found: ", pattern)
		df[[i]]
	}
	num <- function(x) {
		y <- trimws(as.character(x))
		y[y %in% c("", "NA", "-")] <- NA_character_
		y[grepl("^<", y)] <- "0"
		as.numeric(y)
	}

	d1 <- data.frame(
		variety_code = trimws(as.character(pick(r1, "^INSTN$"))),
		rep = as.integer(pick(r1, "^REP$")),
		yield_moisture_min = 100 - num(pick(r1, "Dry matter")),
		tuber_Fe = num(pick(r1, "^Fe \\(mg/kg,DW\\)$")) / 1000,
		tuber_Mn = num(pick(r1, "^Mn \\(mg/kg,DW\\)$")) / 1000,
		tuber_B = num(pick(r1, "^B \\(mg/kg,DW\\)$")) / 1000,
		tuber_Cu = num(pick(r1, "^Cu \\(mg/kg,DW\\)$")) / 1000,
		tuber_Zn = num(pick(r1, "^Zn \\(mg/kg,DW\\)$")) / 1000,
		tuber_Al = num(pick(r1, "^Al \\(mg/kg,DW\\)$")) / 1000,
		tuber_Se = num(pick(r1, "^Se \\(mg/kg,DW\\)$")) / 1000,
		tuber_Pb = num(pick(r1, "^Pb \\(mg/kg,DW\\)$")) / 1000,
		tuber_Cd = num(pick(r1, "^Cd \\(mg/kg,DW\\)$")) / 1000,
		tuber_Mo = num(pick(r1, "^Mo \\(mg/kg,DW\\)$")) / 1000,
		tuber_Co = num(pick(r1, "^Co \\(mg/kg,DW\\)$")) / 1000,
		tuber_Ni = num(pick(r1, "^Ni \\(mg/kg,DW")) / 1000
	)
	d2 <- data.frame(
		variety_code = trimws(as.character(pick(r2, "^INSTN$"))),
		variety = trimws(as.character(pick(r2, "^Accession name$"))),
		rep = as.integer(pick(r2, "^REP$")),
		vitamin_C = num(pick(r2, "Ascorbic acid \\(mg/100g,FW\\)")),
		yield_moisture_vit = 100 - num(pick(r2, "Dry matter"))
	)
	d <- merge(d2, d1, by=c("variety_code", "rep"), all=TRUE)
	d$yield_moisture <- ifelse(is.na(d$yield_moisture_min), d$yield_moisture_vit, d$yield_moisture_min)
	d$yield_moisture_min <- NULL
	d$yield_moisture_vit <- NULL
	d$crop <- "potato"
	d$treatment <- d$variety
	# Planting/harvest dates and coordinates from TMIN200312_MUQUI_Varieties.xls (Minimal/Identification/Installation)
	d$planting_date <- "2003-12-04"
	d$harvest_date <- "2004-05-04"
	d$country <- "Peru"
	d$adm1 <- "Junín"
	d$adm2 <- "Jauja"
	d$adm3 <- "Muqui"
	d$location <- "Muqui"
	d$elevation <- 3366
	d$latitude <- -11.8336
	d$longitude <- -75.4343
	d$geo_from_source <- TRUE
	d$trial_id <- "Muqui_2003"
	d$plot_id <- paste(d$variety_code, d$rep, sep="_")
	d$irrigated <- NA
	d$N_fertilizer <- as.numeric(NA)
	d$P_fertilizer <- as.numeric(NA)
	d$K_fertilizer <- as.numeric(NA)
	d$yield_part <- "tubers"
	d$yield <- as.numeric(NA)
	d$yield_isfresh <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d)
}
