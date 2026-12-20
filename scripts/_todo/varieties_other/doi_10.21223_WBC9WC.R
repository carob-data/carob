# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Near-duplicate of already-processed doi:10.21223/P3/IC6ZEY (same Continuous Storage Root Bulking workbooks; raw xlsx sizes 1126668 vs 1126079 bytes). Prefer the finished IC6ZEY script unless WBC9WC is confirmed as a distinct version.

## NEW VARIABLES
# bulking_score: continuous storage-root formation and bulking ability score (1-9).

carob_script <- function(path) {

"
Dataset for: Continuous Storage Root Formation and Bulking in Sweetpotato

The data set for the 'Continuous Storage Root Formation and Bulking in sweetpotato ' Gates Open Research paper has on-station plant breeding trials conducted at Namulonge and Serere in Wakiso and Serere districts respectively between 2016 and 2017 leading to an original research article. The on-station data are in Excel format for Sweetpotato Breeding Protocol (manual) http://www.sweetpotatoknowledge.org/). The on-station data on Continuous storage root formation and bulking scores, root numbers, vegetative growth data, and root weight from plots over 4 harvesting times used to estimate growth overtime and compute root yield, and biomass yield was the basis for the article. The pdf file has details on background information, site description, materials and methods, analysis, results and discussion, and relevant tables and illustrations. Supporting raw data and analysis tables include spreadsheets for singles harvests (at 90, 120, 150 and 180 Days after planting), the combined data sheet for all seasons and locations, and its respective analysis tables, summary means and breeding value estimations.
"

	issues <- "
	Coordinates are approximate research station locations (geo_from_source = FALSE).
	Commercial/non-commercial root weights are kg/plot without plot area, so not converted to kg/ha.
	SRY reaches about 112 t/ha; left as recorded.
	"

	notes <- "
	On-station sweetpotato bulking trials at Namulonge (Wakiso) and Serere, Uganda; seasons 2017A/2017B.
	HT 1-4 map to harvest at 90/120/150/180 DAP from workbook structure; SRY and VY are t/ha.
	Variety names from material list; entry code kept when the list has no name.
	\"*\" is the missing marker (read as text then coerced).
	Missing: irrigated, N_fertilizer, P_fertilizer, K_fertilizer, yield_moisture, harvest_date.
	Not processed: ANOVA, means, and regression sheets.
	Not processed: Root counts, root length/diameter, vine weight kg/plot, senescence (plot area or units missing).
	Not processed: Continuous_Storage_Root_Bulking_Data_Dictionary.xls: codebook only.
	"

	uri <- "doi:10.21223/WBC9WC"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; MAK; ISABU",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;fwy_residue;harvest_index;pest_severity;bulking_score",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Continuous_Storage_Root_Bulking_Data and Analysis.xlsx"]
	f1 <- ff[basename(ff) == "Continuous_Storage_Root_Bulking_Material_list.xlsx"]

	# "*" missing marker; read as text then coerce to avoid coercion warnings
	r <- readxl::read_excel(f, sheet="8_Combined harvests", col_types="text")
	r1 <- carobiner::read.excel(f1)
	names(r1) <- trimws(names(r1))

	to_num <- function(x) {
		z <- trimws(as.character(x))
		z[!nzchar(z) | z == "*" | z == "NA"] <- NA_character_
		as.numeric(z)
	}

	ht <- as.integer(to_num(r$HT))
	dap <- c("1"=90L, "2"=120L, "3"=150L, "4"=180L)[as.character(ht)]
	loc <- as.integer(to_num(r$Loc))
	seas <- as.integer(to_num(r$Seas))
	code <- trimws(as.character(r$ENTRY))
	name <- trimws(as.character(r1$Names))
	names(name) <- trimws(as.character(r1$Code))
	variety <- unname(name[code])
	variety <- ifelse(is.na(variety), code, variety)

	weevil <- to_num(r$Weevil)
	d <- data.frame(
		country = "Uganda",
		location = ifelse(loc == 1L, "Namulonge", ifelse(loc == 2L, "Serere", NA_character_)),
		adm1 = ifelse(loc == 1L, "Wakiso", ifelse(loc == 2L, "Serere", NA_character_)),
		latitude = ifelse(loc == 1L, 0.534, ifelse(loc == 2L, 1.502, NA_real_)),
		longitude = ifelse(loc == 1L, 32.620, ifelse(loc == 2L, 33.450, NA_real_)),
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "approximate; NaCRRI Namulonge / NaSARRI Serere",
		planting_date = "2017",
		season = ifelse(seas == 1L, "first", ifelse(seas == 2L, "second", NA_character_)),
		variety = variety,
		variety_code = code,
		treatment = variety,
		rep = as.integer(to_num(r$Rep)),
		plot_id = trimws(as.character(r$Plot)),
		DAP = as.integer(dap),
		harvest_days = as.integer(dap),
		crop = "sweetpotato",
		yield = to_num(r$SRY) * 1000,
		yield_part = "roots",
		yield_isfresh = TRUE,
		yield_moisture = as.numeric(NA),
		fwy_residue = to_num(r$VY) * 1000,
		pest_species = ifelse(!is.na(weevil), "sweetpotato weevil", NA_character_),
		pest_severity = as.character(weevil),
		severity_scale = ifelse(!is.na(weevil), "1-5", NA_character_),
		bulking_score = to_num(r$CSRFAB),
		harvest_index = to_num(r$HI),
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		stringsAsFactors = FALSE
	)
	d$trial_id <- paste(d$location, ifelse(seas == 1L, "2017A", "2017B"), sep="_")
	d$yield_part[is.na(d$yield)] <- NA_character_
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
