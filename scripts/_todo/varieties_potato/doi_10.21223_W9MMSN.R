# R script for "carob"
# license: GPL (>=3)

## NOTES
# Rows are 01_Fieldbook_TMIN200312_MUQUI_Varieties.txt (tab-separated, Latin-1).
# Dry matter is labeled Percentage Dry matter(%). Iron and zinc DW columns (mg/kg) are converted to mg/g DW (tuber_Fe, tuber_Zn). FW columns (mg/100g) are omitted because they equal DW * DM / 1000 in the source workbook.
# Values that start with "<" are below-detection limits and are stored as 0.
# Coordinates are the bounding box: southLatitude -11.8336, westLongitude -75.4343. Place names are in the file (Muqui, Jauja, Junin, Peru).

## ISSUES
# No tuber yield in kg/ha, no fertilizer, and no planting or harvest date. Year is 2004.
# The file spells the country Perú. It is stored as Peru.

## NOT PROCESSED
# TMIN200312_MUQUI_Varieties.xls and TVIT200312_MUQUI_Varieties.xls: workbook summaries. The tab file has one row per replicate.
# Mn, B, Cu, Al, Se, Pb, Cd, Mo, Co, and Ni columns. The mapped minerals are dry matter, iron, and zinc.
# 03_Material_list.txt: not read. columns: CIP number, Breeder Code or Collecting Number, Accession name. Observation records are missing from d until this file is standardized.
# 04_Datadictionary.txt: documentation or a codebook, not an observation table.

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
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_Fieldbook_TMIN200312_MUQUI_Varieties.txt"]
	r <- utils::read.delim(f, fileEncoding="latin1", check.names=FALSE)
	names(r) <- trimws(names(r))
	pick <- function(pattern) {
		i <- grep(pattern, names(r))[1]
		if (is.na(i)) stop("column not found: ", pattern)
		r[[i]]
	}
	num <- function(x) {
		y <- trimws(as.character(x))
		y[y %in% c("", "NA")] <- NA_character_
		y[grepl("^<", y)] <- "0"
		as.numeric(y)
	}

	d <- data.frame(
		crop = "potato",
		variety_code = trimws(as.character(pick("^INSTN$"))),
		variety = trimws(as.character(pick("^Accession name$"))),
		rep = as.integer(pick("^REP$")),
		yield_moisture = 100 - num(pick("Dry matter")),
		tuber_Fe = num(pick("^Fe \\(mg/kg,DW\\)$")) / 1000,
		tuber_Zn = num(pick("^Zn \\(mg/kg,DW\\)$")) / 1000,
		planting_date = "2004",
		country = trimws(as.character(pick("^Country$"))),
		adm1 = trimws(as.character(pick("^Departament$"))),
		adm2 = trimws(as.character(pick("^Province$"))),
		adm3 = trimws(as.character(pick("^District$"))),
		location = trimws(as.character(pick("^Locality$"))),
		latitude = -11.8336,
		longitude = -75.4343,
		geo_from_source = TRUE,
		geo_source = "Dataverse bounding box",
		trial_id = "Muqui_2004",
		on_farm = NA,
		is_survey = FALSE,
		irrigated = NA
	)
	d$treatment <- d$variety
	d$country[d$country %in% c("Perú", "Peru ")] <- "Peru"
	d$plot_id <- paste(d$variety_code, d$rep, sep="_")

	carobiner::write_files(path, meta, d)
}
