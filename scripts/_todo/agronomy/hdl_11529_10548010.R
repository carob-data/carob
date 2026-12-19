# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cob_length: maize cob length (cm)
# kernel_rows: number of kernel rows per cob
# grains_per_cob: number of grains per cob

carob_script <- function(path) {

"
Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory validation trials were conducted comparing to existing practices and to find out suitable and more profitable crop production practices, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

	notes <- "
	Rabi 2014-15 maize validation trial in Cooch Behar, West Bengal (sheet Opp-Maize); approximate district coordinates imputed.
	Grain, unlabeled stover (y_residue), and biomass (y_total) converted from t/ha to kg/ha; harvest index converted to percent.
	Tillage mapped as CT conventional and ZT none; harvesting area is 2 m2 on all rows.
	MISSING: N_fertilizer, P_fertilizer, K_fertilizer, yield_moisture, planting_date, harvest_date (not in workbook).
	NOT PROCESSED: summary means to right of HI, pv summary sheet, code lookup sheet, raw cob/grain/straw gram weights.
	"

	uri <- "hdl:11529/10548010"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIMMYT; UBKV",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;land_prep_method",
		response_vars = "yield;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Rabi 2014-15-validation trials-all nodes-Choochbehar.xlsx"]
	r <- carobiner::read.excel(f, sheet="Opp-Maize")
	r <- r[!is.na(r$VAR), ]

	till <- trimws(as.character(r$TILLAGE))
	prep <- ifelse(till == "CT", "conventional", ifelse(till == "ZT", "none", NA_character_))

	d <- data.frame(
		country = "India",
		adm1 = "West Bengal",
		adm2 = "Cooch Behar",
		location = carobiner::fix_name(trimws(as.character(r$NODE)), "title"),
		latitude = 26.324,
		longitude = 89.448,
		trial_id = paste(carobiner::fix_name(trimws(as.character(r$NODE)), "title"), "2014-15"),
		rep = as.integer(r$REP),
		crop = "maize",
		variety = trimws(as.character(r$VAR)),
		treatment = paste(trimws(as.character(r$VAR)), till),
		land_prep_method = prep,
		season = "rabi",
		yield_part = "grain",
		yield = as.numeric(r$`Gy(t/ha)`) * 1000,
		plant_height = as.numeric(r$HEIGHT...5),
		seed_weight = as.numeric(r$`1000 GR WEIGHT...14`),
		harvest_index = as.numeric(r$HI) * 100,
		y_residue = as.numeric(r$`Stover yield (t/ha)`) * 1000,
		y_total = as.numeric(r$`Biomass (t/ha)`) * 1000,
		cob_length = as.numeric(r$`LENGTH OF COB...11`),
		kernel_rows = as.numeric(r$`NO. OF ROWS...10`),
		grains_per_cob = as.numeric(r$`NO, OF GRAINS...12`),
		plot_area = as.numeric(r$`Harvesting area`),
		on_farm = TRUE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)

	d$record_id <- as.integer(seq_len(nrow(d)))
	d$geo_uncertainty <- ifelse(d$geo_from_source, NA_real_, 15000)
	d$geo_source <- ifelse(d$geo_from_source, NA_character_, "gazetteer")
	carobiner::write_files(path, meta, d, notes=notes)
}
