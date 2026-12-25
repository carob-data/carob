# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# The five field trials in this dataset (Bugeshi, Burera, Gihonga, Muhoza, Nyabihu; season 2016A)
# are the same 149 plots as in doi_10.21223_CEDN2O. They are not processed here.

carob_script <- function(path) {

"
Dataset for: Late blight resistant varieties adapted to humid highland sub-tropical agro-ecologies in SSA

Yield data of nine selected clones in Rwanda 2014B-2016A
"

issues <- "
	The third site is called both Sigara and Sigira in the source data; assumed to be Sigira (Nyamagabe).
	The unit of FeDW and ZnDW is not stated; assumed to be mg/kg dry matter.
"

notes <- "
	Only the dry matter, iron and zinc content of tubers (XRF analysis, season 2013-14) are processed. The records are means by variety and site.
	Coordinates for Sigira are those that were reported for the 2016 trial at that station in doi_10.21223_MBBV5A.
	Tamira station is in Bugeshi sector (https://www.rab.gov.rw); the coordinates are the centroid of that sector.
	MISSING: yield, fertilizer, irrigation, exact planting and harvest dates.

	NOT PROCESSED
	4034_Bugeshi.xlsx, 4034_Burera.xlsx, 4034_Gihonga.xlsx, 4034_Muhoza.xlsx, 4034_Nyabihu.xlsx: the same plots as in doi_10.21223_CEDN2O. That dataset has corrected weights for three plots (Gihonga plots 20 and 29, Bugeshi plot 12).
	4034_Summary_yield2014.xlsx: site means in g per plant for 2014B-2015B; the plant density is not given.
"

	uri <- "doi:10.21223/B2TD15"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "4034_Summary_minerals2013_2014.xlsx"]

	# variety means by site
	r <- carobiner::read.excel(f, fix_names=TRUE)

	d1 <- data.frame(
		location = "Tamira",
		variety = r$Accession_number,
		yield_moisture = 100 - r$Dry.matter_Mean_Tamira,
		tuber_Fe = r$FeDW_Means_Tamira / 1000,
		tuber_Zn = r$ZnDW_Means_Tamira / 1000
	)
	d2 <- data.frame(
		location = "Kinigi",
		variety = r$Accession_number,
		yield_moisture = 100 - r$Dry.matter_.Mean_kinigi,
		tuber_Fe = r$FeDW_Mean_Kinigi / 1000,
		tuber_Zn = r$ZnDW_mean_kinigi / 1000
	)
	d3 <- data.frame(
		location = "Sigira",
		variety = r$Accession_number,
		yield_moisture = 100 - r$Dry.matter._Mean_Sigara,
		tuber_Fe = r$FeDW_Mean_Sigira / 1000,
		tuber_Zn = r$ZnDW_Mean_Sigira / 1000
	)
	d <- rbind(d1, d2, d3)

	geo <- data.frame(
		location = c("Tamira", "Kinigi", "Sigira"),
		adm1 = c("Iburengerazuba", "Amajyaruguru", "Amajyepfo"),
		adm2 = c("Rubavu", "Musanze", "Nyamagabe"),
		adm3 = c("Bugeshi", "Kinigi", "Uwinkingi"),
		latitude = c(-1.5436, -1.4466, -2.502),
		longitude = c(29.3743, 29.5875, 29.3883),
		geo_uncertainty = c(4704, 2000, 100),
		geo_source = c("GADM 4.1, adm3", "LLM memory", "doi:10.21223/MBBV5A"),
		elevation = c(2400, NA, 2336)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	d$treatment <- d$variety
	d$variety_traits <- ifelse(d$variety %in% c("Cruza", "Victoria"), "check", NA)
	d$country <- "Rwanda"
	d$geo_from_source <- FALSE
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$planting_date <- "2013"
	d$trial_id <- paste0(d$location, "_2013")
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
