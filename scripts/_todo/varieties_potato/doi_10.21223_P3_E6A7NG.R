# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pest_pressure: level of adult leaf miner fly infestation of the trial ("intermediate" or "high")
# pest_exposure: exposure number (1 = first exposure, 2 = second exposure; one season each)

carob_script <- function(path) {

"
Dataset for: Standard Evaluation Trial for Leaf Miner Fly

Adult females of L. huidobrensis use their ovipositor to make holes on the top and bottom sides of the leaves, causing the production of exudates that feed adult males and females. The larval stage is the most destructive because the mining reduces the photosynthetic ability of the plant. Larval damage in a growing plant follows a well-established pattern: the larvae attack the plant from the bottom, and later the rest of the plant becomes infested as well. The rate and level of infestation of plants are affected by varietal differences, age, and the physiological state of the plant. The procedure for evaluation of advanced clones to Leaf Miner Fly (LMF) resistance involves trials over 2 seasons under moderate and high adult infestation. All evaluation trials include a susceptible local variety as a control. However, in the case of evaluation under high infestation, a resistant variety should be included as well. The LMF population level was monitored to study the population dynamic throughout the experimental exposure. Three readings of the accumulative percentage of foliage damage were made randomly on 5 individuals plants within each experimental plot to determine the level of resistance. Evaluation for Leaf Miner Fly resistance was conducted for 205 advance clones. The results showing different reaction types (susceptible, highly susceptible, resistant, moderately resistant and highly resistant).
"

issues <- "
	Dataverse names Cañete and Ica without linking them to sets or rows, so no coordinates are assigned.
"

notes <- "
	Accumulated percentage of foliage damage is in long as pest_severity (severity_scale 0-100).
	Each clone was read three times (order) in up to four trials (pest_pressure x pest_exposure).
	The control block names no cultivar; the control class is in variety_traits.
	The four Set 1-2 checks have no CIP number, so their class is also used for variety.
	MISSING
	No yield, yield_part, fertilizer, irrigation, planting or harvest dates, and no coordinates.
	NOT PROCESSED
	High pressure 2nd Exposure (columns 13-15): empty for every clone and every check.
	Reaction type (column 16), the overall resistance class of the clone (extreme resistance to highly susceptible); the foliage damage readings it summarizes are in long.
	Data_Dictionary.xls: codebook; its scales are used above.
"

	uri <- "doi:10.21223/P3/E6A7NG"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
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
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Leaf Miner Fly.xls"]
	## one sheet with a three-row header (group label, exposure, evaluation number).
	## The control block at the bottom has its own three-row header and, unlike the other
	## workbooks of this series, the same column layout: column 2 holds the control class
	## (the header calls it "Clone"), column 3 the CIP number, and the damage stays in 4-15.
	r <- carobiner::read.excel(f, col_names=FALSE, col_types="text", na=c("", "-", "Pend"))

	## 205 advanced clones, then 9 checks below the second header
	main <- r[grepl("^CIP", trimws(r[[2]])), ]
	ctrl <- r[(max(which(trimws(r[[2]]) == "Clone")) + 3L):nrow(r), ]
	stopifnot(nrow(main) == 205, nrow(ctrl) == 9, !any(is.na(ctrl[[1]])))

	b <- rbind(main, ctrl)
	set <- trimws(b[[1]])
	## the checks of Sets 1-2 are named by their class only; the others by their CIP number
	class <- c(rep(NA_character_, nrow(main)), tolower(trimws(ctrl[[2]])))
	code <- c(trimws(main[[2]]), trimws(ctrl[[3]]))
	variety <- ifelse(is.na(code), class, code)

	d <- data.frame(
		trial_id = paste0("LMF_set", set),
		country = "Peru",
		crop = "potato",
		variety = variety,
		variety_code = code,
		variety_population = c(trimws(main[[3]]), rep(NA_character_, nrow(ctrl))),
		variety_traits = class,
		treatment = variety,
		plot_id = paste(set, variety, sep="-"),
		stress = "pests",
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)
	d$record_id <- seq_len(nrow(d))
	stopifnot(!anyDuplicated(d$plot_id))

	## columns 4-15 are the accumulated % foliage damage of three evaluations, for the
	## 1st and 2nd exposure under intermediate pressure and then under high pressure
	k <- data.frame(
		column = 4:15,
		pest_pressure = rep(c("intermediate", "high"), each=6),
		pest_exposure = rep(c(1L, 2L), each=3, times=2),
		order = rep(1:3, 4)
	)
	dlong <- do.call(rbind, lapply(seq_len(nrow(k)), function(i)
		data.frame(
			record_id = d$record_id,
			order = k$order[i],
			pest_pressure = k$pest_pressure[i],
			pest_exposure = k$pest_exposure[i],
			pest_species = "Liriomyza huidobrensis",
			pest_severity = as.character(as.numeric(b[[k$column[i]]])),
			severity_scale = "0-100"
		)
	))
	dlong <- dlong[!is.na(dlong$pest_severity), ]
	rownames(d) <- NULL
	rownames(dlong) <- NULL
	stopifnot(!anyDuplicated(dlong[, c("record_id", "pest_pressure", "pest_exposure", "order")]))

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
