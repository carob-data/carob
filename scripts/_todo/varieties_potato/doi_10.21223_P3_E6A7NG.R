# R script for "carob"
# license: GPL (>=3)

## NOTES
# Long table stores accumulative % foliage damage (pest_severity) across 2 pressures x 2 exposures x 3 evaluations (order = 1..12).
# Control block at bottom puts control class in col 2 and CIP number in col 3; 4 unnamed Set 1-2 control rows are omitted.

## ISSUES
# Dataverse names Cañete and Ica without linking sets to sites, so no coordinates are assigned.
# No yield, fertilizer, irrigation, planting date, or harvest date.

## NEW VARIABLES
# check_role_: control class on the check block.
# reaction_: leaf miner fly resistance reaction class as recorded.
# pressure_: pest infestation pressure ("intermediate" or "high").
# exposure_: exposure season number (1 or 2).

## NOT PROCESSED
# Primary Trait in Leaf Miner Fly.xls.
# Data_Dictionary.xls: codebook.


carob_script <- function(path) {

"
Dataset for: Standard Evaluation Trial for Leaf Miner Fly

Adult females of L. huidobrensis use their ovipositor to make holes on the top and bottom sides of the leaves, causing the production of exudates that feed adult males and females. The larval stage is the most destructive because the mining reduces the photosynthetic ability of the plant. Larval damage in a growing plant follows a well-established pattern: the larvae attack the plant from the bottom, and later the rest of the plant becomes infested as well. The rate and level of infestation of plants are affected by varietal differences, age, and the physiological state of the plant. The procedure for evaluation of advanced clones to Leaf Miner Fly (LMF) resistance involves trials over 2 seasons under moderate and high adult infestation. All evaluation trials include a susceptible local variety as a control. However, in the case of evaluation under high infestation, a resistant variety should be included as well. The LMF population level was monitored to study the population dynamic throughout the experimental exposure. Three readings of the accumulative percentage of foliage damage were made randomly on 5 individuals plants within each experimental plot to determine the level of resistance. Evaluation for Leaf Miner Fly resistance was conducted for 205 advance clones. The results showing different reaction types (susceptible, highly susceptible, resistant, moderately resistant and highly resistant).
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
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Leaf Miner Fly.xls"]
	r <- carobiner::read.excel(f, col_names=FALSE, col_types="text", .name_repair="minimal")
	clean <- function(x) {
		x <- gsub("\u00a0", " ", as.character(x), fixed=TRUE)
		x <- trimws(x)
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}
	num <- function(x) {
		x <- clean(x)
		ok <- !is.na(x) & grepl("^-?[0-9]+(\\.[0-9]+)?$", x)
		out <- rep(NA_real_, length(x))
		out[ok] <- as.numeric(x[ok])
		out
	}

	main_i <- which(grepl("^CIP", clean(r[[2]])))
	m <- r[main_i, ]
	set_m <- clean(m[[1]])
	clone_m <- clean(m[[2]])
	d1 <- data.frame(
		trial_id = paste0("LMF_set", set_m),
		country = "Peru",
		crop = "potato",
		variety = clone_m,
		variety_code = clone_m,
		treatment = clone_m,
		check_role_ = NA_character_,
		reaction_ = clean(m[[16]]),
		plot_id = paste(set_m, clone_m, sep = "-"),
		stress = "pests",
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)

	hdr <- which(clean(r[[2]]) == "Clone" & seq_len(nrow(r)) > max(main_i))[1]
	ctrl <- r[(hdr + 3L):nrow(r), ]
	code_c <- clean(ctrl[[3]])
	keep_c <- !is.na(code_c)
	ctrl <- ctrl[keep_c, ]
	set_c <- clean(ctrl[[1]])
	code_c <- code_c[keep_c]
	d2 <- data.frame(
		trial_id = paste0("LMF_set", set_c),
		country = "Peru",
		crop = "potato",
		variety = code_c,
		variety_code = code_c,
		treatment = code_c,
		check_role_ = clean(ctrl[[2]]),
		reaction_ = clean(ctrl[[16]]),
		plot_id = paste(set_c, code_c, sep = "-"),
		stress = "pests",
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)

	d <- rbind(d1, d2)
	d$record_id <- seq_len(nrow(d))
	r_all <- rbind(m, ctrl)

	# Columns 4-15: intermediate exposure 1 & 2, then high exposure 1 & 2, three evaluations each.
	blocks <- data.frame(
		start = c(4, 7, 10, 13),
		pressure = c("intermediate", "intermediate", "high", "high"),
		exposure = c(1L, 2L, 1L, 2L)
	)
	parts <- list()
	for (b in seq_len(nrow(blocks))) {
		for (ev in 1:3) {
			val <- num(r_all[[blocks$start[b] + ev - 1]])
			keep <- !is.na(val)
			if (!any(keep)) next
			parts[[length(parts) + 1]] <- data.frame(
				record_id = d$record_id[keep],
				order = (b - 1L) * 3L + ev,
				pressure_ = blocks$pressure[b],
				exposure_ = blocks$exposure[b],
				pest_species = "Liriomyza huidobrensis",
				pest_severity = as.character(round(val[keep], 2))
			)
		}
	}
	dlong <- do.call(rbind, parts)
	rownames(d) <- NULL
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long = dlong)
}
