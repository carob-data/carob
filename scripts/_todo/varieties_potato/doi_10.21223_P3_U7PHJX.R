# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Standard Evaluation Trial for Root Knot Nematode

Plant aboveground symptoms are not specific. Weak to growth and small, chlorotic leaves that wilt quickly in warm weather is typical. Infected roots show knots or galls of variable size depending on the extent of the damage. Tubers may also become infected and show galls, deformations, or internal symptoms of nematode disease. Strong attacks cause the early death of infected plants (CIP, 1996). Root Knot Nematode (Meloidogyne incognita) resistance trials were conducted for 205 clones at two endemic places. The set experiments include natural field exposure and greenhouse pot test. Different reactions type was recording: highly susceptible, moderately susceptible, susceptible and moderately resistant.
"

issues <- "
	Dataverse names San Ramon (Chanchamayo) and Ica without linking them to rows, so no coordinates.
"

notes <- "
	The greenhouse pot test First Trial score is pest_severity on the dictionary's 1-7 scale.
	A pot test is a variety-trait experiment, so the dataset is kept in the varieties group.
	The control block inserts a Cultivar Name column, shifting its trait columns one to the right.
	The control class is in variety_traits; it is also used for variety where no cultivar is named.
	The Set 2 resistant check has neither a score nor a reaction type; it is kept.
	The CIP numbers of the checks are stored as numbers, so 386768.1 reads as 386768.09999999998.
	MISSING
	No yield, yield_part, fertilizer, irrigation, planting or harvest dates, and no coordinates.
	NOT PROCESSED
	Reaction Type (column 10, column 11 of the control block), the overall resistance class of the clone; it disagrees with the 1-7 score of the dictionary, which is pest_severity: 136 of the clones scored 4 (moderately susceptible) are called susceptible.
	Field Infection (Rep. I-III and AVG): \"Pend\" for 95 clones, empty for the other 110 and all checks.
	Greenhouse Pot Test Second Trial: \"Pend\" for 95 clones, empty for the other 110 and all checks.
	Data_Dictionary.xls: codebook; its scale is used above.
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
		response_vars = "pest_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Root Knot Nematode.xls"]
	## one sheet with a two-row header; the control block at the bottom has its own
	## two-row header and an extra "Cultivar Name" column (see notes)
	r <- carobiner::read.excel(f, col_names=FALSE, col_types="text", na=c("", "-", "Pend"))

	## 205 advanced clones, then 9 checks below the second header
	m <- r[grepl("^CIP", trimws(r[[2]])), ]
	ctrl <- r[(which(trimws(r[[2]]) == "Control") + 2L):nrow(r), ]
	stopifnot(nrow(m) == 205, nrow(ctrl) == 9, !any(is.na(ctrl[[1]])))

	cultivar <- trimws(ctrl[[4]])
	class <- tolower(trimws(ctrl[[2]]))
	cip <- ifelse(is.na(ctrl[[3]]), NA_character_, paste0("CIP", round(as.numeric(ctrl[[3]]), 2)))
	variety <- c(trimws(m[[2]]), ifelse(is.na(cultivar), class, cultivar))
	set <- c(trimws(m[[1]]), trimws(ctrl[[1]]))

	d <- data.frame(
		trial_id = paste0("RKN_set", set),
		country = "Peru",
		crop = "potato",
		variety = variety,
		variety_code = c(trimws(m[[2]]), cip),
		variety_population = c(trimws(m[[3]]), rep(NA_character_, nrow(ctrl))),
		variety_traits = c(rep(NA_character_, nrow(m)), class),
		treatment = variety,
		plot_id = paste(set, variety, sep="-"),
		pest_species = "Meloidogyne incognita",
		pest_severity = c(trimws(m[[8]]), trimws(ctrl[[9]])),
		severity_scale = "1-7",
		stress = "pests",
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)
	rownames(d) <- NULL
	stopifnot(!anyDuplicated(d$plot_id))

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
