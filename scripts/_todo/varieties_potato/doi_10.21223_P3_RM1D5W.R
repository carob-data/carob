# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cooking_time_score: time needed to cook the tubers, as the ordinal score of the dictionary;
#   1 = 10-15, 2 = 16-20, 3 = 21-25, 4 = 26-30, 5 = > 30 minutes
# cooking_quality_score: consistency of the cooked tuber, as the ordinal score of the dictionary;
#   1 = totally solid and firm (A), 2 = solid (AB), 3 = partially solid (B),
#   4 = partially and slightly disintegrated (BC), 5 = partially disintegrated (C),
#   6 = totally disintegrated (CD), 7 = totally and strongly disintegrated (D)
# cooking_darkening_score: darkening of the tuber immediately after cooking;
#   1 = light, 2 = moderately light, 3 = moderately dark, 4 = dark

## NEW VALUES
# variety_traits: "cooking variety" is the class of the control varieties in the control block

carob_script <- function(path) {

"
Dataset for:  Standard evaluation trial  for cooking quality documentation of CIP advanced breeding clones

The primary objective of evaluating post-harvest traits is obtain information about the potential or aptitude of  advanced clones for diverse end-uses, ranging from fresh consumption to processed products. The interpretation of these evaluations provides important information to guide potato breeding and selection programs, as well as for the recommendation of varieties for specific uses. Therefore, CIP has adopted standard procedure for determining cooking quality for evaluation of advanced clonal selections. Variables such as  cooking time, cooking type/quality, darkening and flesh color were evaluated for each clone. In addition if a taste panel is available taste and texture is are assessed. The clones are classified as: slightly soggy, moderately soggy  and very mealy.
"

issues <- "
	Dataverse lists La Molina and Huancayo but does not link them to rows or sets; no coordinates assigned.
	The sheet records no environment or season, so a set is the only grouping of the evaluations.
"

notes <- "
	The codes of cooking time (minute classes) and cooking quality (A to D) are converted to the ordinal scores of the dictionary.
	tuber_flavor (1 = very poor to 5 = very good) and tuber_texture (1 = watery to 5 = mealy) are taste panel averages, reported for sets 1 and 2 only.
	Cooking time, quality, darkening and flesh color were recorded for sets 3-6 only.
	flesh_color is the color of the flesh after cooking; two colors are separated by \";\".
	The control block at the bottom has its own header row and all its columns are one to the right.
	Control rows of sets 1 and 2 have no CIP number or cultivar name; their control class is used as variety.
	Control CIP numbers are stored as numbers (720043, 386768.09999999998); the \"CIP\" prefix and 386768.1 are restored.
	MISSING
	yield, yield_part, planting and harvest dates, fertilizer, irrigation and coordinates are not reported.
	NOT PROCESSED
	Classification (slightly soggy, moderately soggy, very mealy), a class derived from the texture score.
	Standard Evaluation Trial for cooking quality Dictionary.xls: codebook.
"

	uri <- "doi:10.21223/P3/RM1D5W"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "cooking_time_score;cooking_quality_score;cooking_darkening_score;flesh_color;tuber_flavor;tuber_texture",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Standard Evaluation Trial for cooking quality Data.xls"]
	## the control block at the bottom has its own header row, so the sheet is read without names
	r <- carobiner::read.excel(f, sheet="Boiling", col_names=FALSE, col_types="text", na=c("", "-", "Pend"))

	## the main block (one row per clone) ends before the header of the control block
	ictrl <- which(r[[2]] == "Control")
	m <- r[grepl("^CIP", r[[2]]) & (seq_len(nrow(r)) < ictrl), ]
	d1 <- data.frame(
		set = m[[1]],
		variety = m[[2]],
		variety_code = m[[2]],
		variety_population = m[[3]],
		variety_traits = NA_character_,
		cooking_time_score = m[[4]],
		cooking_quality_score = m[[5]],
		cooking_darkening_score = as.numeric(m[[6]]),
		flesh_color = gsub("/", ";", tolower(m[[7]])),
		tuber_flavor = as.numeric(m[[8]]),
		tuber_texture = as.numeric(m[[9]])
	)

	## control block: set, control class, CIP number, cultivar name; sets 1 and 2 have neither a
	## CIP number nor a cultivar name, so the control class is their only identity. The CIP numbers
	## are stored as numbers, with a rounding error for CIP386768.1
	ct <- r[(ictrl + 1L):nrow(r), ]
	cip <- round(as.numeric(sub("^CIP", "", ct[[3]])), 2)
	d2 <- data.frame(
		set = ct[[1]],
		variety = ifelse(is.na(ct[[4]]), sub("\\.$", "", ct[[2]]), ct[[4]]),
		variety_code = ifelse(is.na(cip), NA_character_, paste0("CIP", cip)),
		variety_population = NA_character_,
		variety_traits = tolower(sub("\\.$", "", ct[[2]])),
		cooking_time_score = ct[[5]],
		cooking_quality_score = ct[[6]],
		cooking_darkening_score = as.numeric(ct[[7]]),
		flesh_color = gsub("/", ";", tolower(ct[[8]])),
		tuber_flavor = as.numeric(ct[[9]]),
		tuber_texture = as.numeric(ct[[10]])
	)

	d <- rbind(d1, d2)
	## the minute classes and the letter codes of the dictionary as its ordinal scores
	d$cooking_time_score <- as.numeric(carobiner::replace_values(d$cooking_time_score,
			c("10-15"="1", "16-20"="2", "21-25"="3", "26-30"="4", ">30"="5")))
	d$cooking_quality_score <- as.numeric(carobiner::replace_values(d$cooking_quality_score,
			c("A"="1", "AB"="2", "B"="3", "BC"="4", "C"="5", "CD"="6", "D"="7")))
	d$trial_id <- paste0("set", d$set)
	d$set <- NULL
	d$crop <- "potato"
	d$country <- "Peru"
	d$treatment <- d$variety
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE

	stopifnot(!anyDuplicated(d[, c("trial_id", "variety")]))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
