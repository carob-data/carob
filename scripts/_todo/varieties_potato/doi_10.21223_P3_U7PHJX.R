# R script for "carob"
# license: GPL (>=3)

## NOTES
# Greenhouse pot test Trial 1 scores (CIP 1-7 ordinal scale per Data_Dictionary.xls) are mapped to pest_severity.
# Shifted control block at bottom is parsed separately; 3 unnamed Set 1-2 control rows without cultivar/CIP ID are omitted.

## ISSUES
# Sites are not linked to sets in the workbook, so no coordinates are assigned.
# No yield, fertilizer, irrigation, or calendar dates.

## NOT PROCESSED
# Field Infection (Rep I-III, AVG) and Greenhouse Second Trial columns in Root Knot Nematode.xls: entirely empty or "Pend".
# Data_Dictionary.xls: codebook.

## NEW VARIABLES
# primary_trait_: breeding group on the clone row.
# check_role_: control class on the check block.
# reaction_: root-knot nematode resistance reaction class.


carob_script <- function(path) {

"
Dataset for: Standard Evaluation Trial for Root Knot Nematode

Plant aboveground symptoms are not specific. Weak to growth and small, chlorotic leaves that wilt quickly in warm weather is typical. Infected roots show knots or galls of variable size depending on the extent of the damage. Tubers may also become infected and show galls, deformations, or internal symptoms of nematode disease. Strong attacks cause the early death of infected plants (CIP, 1996). Root Knot Nematode (Meloidogyne incognita) resistance trials were conducted for 205 clones at two endemic places. The set experiments include natural field exposure and greenhouse pot test. Different reactions type was recording: highly susceptible, moderately susceptible, susceptible and moderately resistant.
"

	uri <- "doi:10.21223/P3/U7PHJX"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=4,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "pest_severity;reaction_",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Root Knot Nematode.xls"]
	r <- carobiner::read.excel(f, col_names=FALSE, col_types="text", .name_repair="minimal")
	clean <- function(x) {
		x <- gsub("\u00a0", " ", as.character(x), fixed=TRUE)
		x <- trimws(x)
		x[!nzchar(x) | x %in% c("NA", "Pend", "-")] <- NA_character_
		x
	}
	num <- function(x) {
		x <- clean(x)
		ok <- !is.na(x) & grepl("^-?[0-9]+(\\.[0-9]+)?$", x)
		out <- rep(NA_real_, length(x))
		out[ok] <- as.numeric(x[ok])
		out
	}
	clean_cip <- function(x) {
		x <- clean(x)
		i <- !is.na(x) & grepl("^[0-9]+(\\.[0-9]+)?$", x)
		x[i] <- paste0("CIP", format(round(as.numeric(x[i]), 2), trim=TRUE, scientific=FALSE))
		sub("\\.0+$", "", x)
	}

	main_i <- which(grepl("^CIP", clean(r[[2]])))
	m <- r[main_i, ]
	set_m <- clean(m[[1]])
	clone_m <- clean(m[[2]])
	d1 <- data.frame(
		trial_id = paste0("RKN_set", set_m),
		country = "Peru",
		crop = "potato",
		variety = clone_m,
		variety_code = clone_m,
		treatment = clone_m,
		primary_trait_ = clean(m[[3]]),
		check_role_ = NA_character_,
		pest_species = "Meloidogyne incognita",
		pest_severity = as.character(num(m[[8]])),
		reaction_ = clean(m[[10]]),
		plot_id = paste(set_m, clone_m, sep = "-"),
		stress = "pests",
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)

	# Control block: 1=Set, 2=Control, 3=CIP Number, 4=Cultivar Name, 9=Greenhouse Trial 1, 11=Reaction Type
	hdr <- which(clean(r[[2]]) == "Control")[1]
	ctrl <- r[(hdr + 2L):nrow(r), ]
	cult <- clean(ctrl[[4]])
	code <- clean_cip(ctrl[[3]])
	keep_c <- !is.na(cult) & !is.na(code)
	ctrl <- ctrl[keep_c, ]
	set_c <- clean(ctrl[[1]])
	cult <- cult[keep_c]
	code <- code[keep_c]
	d2 <- data.frame(
		trial_id = paste0("RKN_set", set_c),
		country = "Peru",
		crop = "potato",
		variety = cult,
		variety_code = code,
		treatment = cult,
		primary_trait_ = NA_character_,
		check_role_ = clean(ctrl[[2]]),
		pest_species = "Meloidogyne incognita",
		pest_severity = as.character(num(ctrl[[9]])),
		reaction_ = clean(ctrl[[11]]),
		plot_id = paste(set_c, code, sep = "-"),
		stress = "pests",
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)
	d <- rbind(d1, d2)
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d)
}
