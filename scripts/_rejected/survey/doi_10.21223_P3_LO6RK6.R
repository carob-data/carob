# R script for "carob"
# license: GPL (>=3)

## REJECTED
# A survey of the adoption of a practice by 2943 beneficiaries of a project, without harvests or yields.
# Nearly all areas were computed from the seed weight or the money spent, with fixed ratios; they were not measured.

## NEW VARIABLES
# extension_support: project extension approach received ("training and field demonstration" or "information message only")
# adopted: whether the household grew potato using zero tillage with rice straw mulch after project support (TRUE/FALSE)
# adoption_seasons: cropping seasons in which the household grew zero-tillage mulched potato (";"-separated)
# non_adoption_reason: reasons reported for not growing zero-tillage mulched potato (";"-separated)
# neighbor_adopters: number of neighbour, relative, or friend households reported to have tried zero-tillage potato in the prior season

carob_script <- function(path) {

"
Dataset for: Farmer uptake of and Constraints to Potato Production through Zero Tillage with Rice Straw Mulch in Coastal Bangladesh

This dataset contains responses from a follow-up survey on the uptake of potato production through zero tillage with rice straw mulch (PZTM) in Dacope and Batiaghata upazilas, Khulna District, coastal Bangladesh. Trained local enumerators administered a structured digital questionnaire from 15 October to 6 November 2025. The survey covered 2,943 project beneficiaries. Of these, 943 received practical training and potato seed for field demonstrations, and 2,000 received information only through Community Nutrition Scholars Program. The dataset records respondent gender, location, extension support, cultivation after project support ended, and retrospective cultivation by season for demonstration participants. It also includes reasons for non-adoption, seed sources, potato varieties, investment in the most recent cropping season, and observations of cultivation by neighbours, relatives, or friends. The data support comparisons of initial uptake by extension approach and analysis of continued use among demonstration participants, alongside constraints to adoption in salinity-affected rice-based farming systems in coastal Bangladesh.
"

issues <- "
	One respondent coded Adoption = No has Y marked for the 2023-2024 season; kept as reported.
	field_size is derived by the source authors from reported seed weight or cash investment (at 8 kg/decimal and 35 BDT/kg) for 1,277 of 1,283 adopters rather than directly measured area.
	Ambiguous variety entries (1,2; 221233) and seed-source text in the variety column (Buy seeds; Storage Seeds & Buy Seeds) are set to NA; numeric codes 78 and 82 are kept as reported.
"

notes <- "
	Follow-up adoption survey of 2,943 households in Dacope and Batiaghata upazilas, Khulna, Bangladesh (Oct-Nov 2025, GIZ project 1475-GIZ0).
	Coordinates and geo_uncertainty are GADM v4.1 level-4 union centroids for all 10 unions (geo_from_source = FALSE, geo_source = \"GADM\"); 64 village names are preserved in location (cleaned typo Kism0t Fultola -> Kismot Fultola).
	Adopting households used zero tillage with rice straw mulch (land_prep_method = \"none\", mulch_type = \"straw\"); field_size converts Equivalent Investment Plot Size from decimals to ha (1 decimal = 0.004046863 ha).
	Variety code 72 mapped to BARI-72 (present in the same column); Diamod/Daiamond fixed to Diamond.
	Missing: yield, yield_part, yield_moisture, planting_date, harvest_date, irrigated, and fertilizer rates are not collected in this adoption survey.
	Not processed: Redundant ODK union/village branch columns (already consolidated in Union name and Village name); Adoption (Field demonstration) (matches Adoption on demo subset); raw investment value/unit and Equivalent Investment Seed (kg) / Amount (taka) (fixed multiples 8 kg/decimal and 35 BDT/kg of Equivalent Investment Plot Size); Data_dictionary_PZTM_Bangladesh_survey.csv.
"

	uri <- "doi:10.21223/P3/LO6RK6"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = "GIZ (1475-GIZ0)",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "adopted;field_size",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 4.6",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Final_PZTM_Survey_Data.xlsx"]

	# Household adoption survey submissions (2,943 beneficiaries)
	r1 <- carobiner::read.excel(f1, sheet="Submissions", col_types="text")

	adopted <- r1[["Adoption"]] == "Yes"

	s22 <- !is.na(r1[["December 2022 to February 2023 (harvested 2 years ago)"]]) &
		r1[["December 2022 to February 2023 (harvested 2 years ago)"]] == "Y"
	s23 <- !is.na(r1[["December 2023 to February 2024 (harvested last year)"]]) &
		r1[["December 2023 to February 2024 (harvested last year)"]] == "Y"
	s24 <- !is.na(r1[["December 2024 to February 2025 (harvested this year)"]]) &
		r1[["December 2024 to February 2025 (harvested this year)"]] == "Y"
	seasons <- vapply(seq_len(nrow(r1)), function(i) {
		v <- c("2022-2023"[s22[i]], "2023-2024"[s23[i]], "2024-2025"[s24[i]])
		if (length(v) == 0L) NA_character_ else paste(v, collapse=";")
	}, character(1))

	# Clean multi-select non-adoption reasons: split on " - ", strip leading option numbers
	reasons <- vapply(r1[["Reasons of not growing (multiple choice)"]], function(x) {
		if (is.na(x) || !nzchar(trimws(x))) return(NA_character_)
		parts <- trimws(strsplit(x, "\\s+-\\s+")[[1]])
		parts <- trimws(sub("^[0-9]+\\.\\s*", "", parts))
		parts <- sub("\\.$", "", parts)
		parts <- parts[nzchar(parts)]
		if (length(parts) == 0L) NA_character_ else paste(unique(parts), collapse=";")
	}, character(1), USE.NAMES=FALSE)

	d <- data.frame(
		trial_id = as.character(r1[["Submission ID"]]),
		hhid = as.character(r1[["CIP ID"]]),
		interview_date = carobiner::parse_dates(r1[["Submission Date"]]),
		survey_year = 2025L,
		country = "Bangladesh",
		adm1 = "Khulna",
		adm2 = "Khulna",
		adm4 = trimws(sub("^[0-9]+\\.\\s*", "", r1[["Union name"]])),
		location = carobiner::fix_name(
			sub("Kism0t", "Kismot", trimws(sub("^[0-9]+\\.\\s*", "", r1[["Village name"]])), fixed=TRUE),
			"title"
		),
		sex = carobiner::replace_values(
			r1[["Gender of the respondent"]],
			c("1. Man", "2. Woman", "3. Others"),
			c("male", "female", "other")
		),
		crop = "potato",
		variety = carobiner::replace_values(
			trimws(r1[["What is the name of potato variety?"]]),
			c("72", "BARi-72, Local Market Seeds", "Daiamond", "Diamod", "Buy seeds", "Storage Seeds & Buy Seeds", "1,2", "221233"),
			c("BARI-72", "BARI-72", "Diamond", "Diamond", NA, NA, NA, NA)
		),
		seed_source = carobiner::replace_values(
			r1[["Where did you get the seed potatoes?"]],
			c("A local market (table potato)", "Own seed stored from the previous season", "Both", "CIP"),
			c("local market", "own seed", "local market; own seed", "CIP")
		),
		land_prep_method = ifelse(adopted, "none", NA_character_),
		mulch_type = ifelse(adopted, "straw", NA_character_),
		# 1 decimal = 1/100 acre = 0.004046863 ha
		field_size = round(as.numeric(r1[["Equivalent Investment Plot Size (decimal)"]]) * 0.004046863, 5),
		extension_support = carobiner::replace_values(
			r1[["Type of support"]],
			c("Training of PZTM and potato seed for a field demonstration", "Only message from CNS"),
			c("training and field demonstration", "information message only")
		),
		adopted = adopted,
		adoption_seasons = seasons,
		non_adoption_reason = reasons,
		neighbor_adopters = ifelse(
			r1[["Did you have someone your neighbors, relatives or friends who tried to grow Zero Tillage Potato last year?"]] == "No",
			0L,
			as.integer(r1[["If Yes, how many households?"]])
		),
		on_farm = TRUE,
		is_survey = TRUE,
		stringsAsFactors = FALSE
	)

	# GADM v4.1 level-4 union centroids and radii for Dacope and Batiaghata upazilas, Khulna
	geo <- data.frame(
		adm4 = c("Batiaghata", "Gangarampur", "Jalma", "Surkhali", "Bajua", "Banishanta", "Dacope", "Laudubi", "Pankhali", "Tildanga"),
		adm3 = c("Batiaghata", "Batiaghata", "Batiaghata", "Batiaghata", "Dacope", "Dacope", "Dacope", "Dacope", "Dacope", "Dacope"),
		longitude = c(89.4929, 89.5078, 89.5272, 89.4552, 89.5415, 89.5646, 89.5070, 89.5580, 89.4867, 89.4411),
		latitude = c(22.7364, 22.6764, 22.7770, 22.6678, 22.5582, 22.4696, 22.5533, 22.5054, 22.6148, 22.5679),
		geo_uncertainty = c(3224, 3320, 4012, 3718, 2878, 2753, 2269, 1954, 3629, 3554),
		geo_from_source = FALSE,
		geo_source = "GADM",
		stringsAsFactors = FALSE
	)

	d <- merge(d, geo, by="adm4", all.x=TRUE)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
