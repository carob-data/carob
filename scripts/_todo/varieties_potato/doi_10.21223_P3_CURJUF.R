# R script for "carob"
# license: GPL (>=3)

## NOTES
# Two blocks in sheet Chips: 319 clones and a shifted control-variety block at the bottom (parsed separately).
# Unnamed Set 1-2 control rows (no CIP number or cultivar name) and AVG summary columns are omitted.

## ISSUES
# Dataverse names La Molina and San Agustín / La Victoria without linking them to lowland/highland rows, so no coordinates are assigned.
# No yield, fertilizer, irrigation, or calendar dates.

## NOT PROCESSED
# Primary Trait, Pigment, and AVG columns in Standard Evaluation Trial for chipping quality Data.xls.
# Standard Evaluation Trial for chipping quality Dictionary.xls: codebook.

## NEW VARIABLES
# environment_: lowland winter, lowland spring, highland dry, or highland rain.
# reducing_sugar_: reducing sugar content (mg/dL).
# oil_absorption_: oil absorption rate (%).
# check_role_: control class on the check block (Good or Other).


carob_script <- function(path) {

"
Dataset for: Standard evaluation trial for chipping quality documentation of CIP advanced breeding clones

The primary objective of evaluating post-harvest traits is obtain information about the potential or aptitude of advanced clones for diverse end-uses, ranging from fresh consumption to processed products. The interpretation of these evaluations provides important information to guide potato breeding and selection programs, as well as for the recommendation of varieties for specific uses. Procedures for determining chipping quality, reducing sugar content, and percentage of oil content have been standardized to document processing quality of advanced clones.
"

	uri <- "doi:10.21223/P3/CURJUF"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "chipping_color;reducing_sugar_;oil_absorption_",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Standard Evaluation Trial for chipping quality Data.xls"]
	r <- carobiner::read.excel(f, sheet="Chips", col_names=FALSE, col_types="text", .name_repair="minimal")
	clean <- function(v) {
		v <- gsub("\u00a0", " ", as.character(v), fixed=TRUE)
		v <- trimws(v)
		v[!nzchar(v)] <- NA_character_
		v
	}
	num <- function(v) {
		v <- clean(v)
		ok <- !is.na(v) & grepl("^-?[0-9]+(\\.[0-9]+)?$", v)
		out <- rep(NA_real_, length(v))
		out[ok] <- as.numeric(v[ok])
		out
	}
	stack_block <- function(mat, set, variety, variety_code, check_role, c_cols, s_cols, o_cols) {
		envs <- c("lowland winter", "lowland spring", "highland dry", "highland rain")
		parts <- lapply(seq_along(envs), function(k) {
			data.frame(
				trial_id = paste0("set", set, "_", gsub(" ", "_", envs[k])),
				variety = variety,
				variety_code = variety_code,
				treatment = variety,
				check_role_ = check_role,
				environment_ = envs[k],
				chipping_color = num(mat[[c_cols[k]]]),
				reducing_sugar_ = if (is.na(s_cols[k])) NA_real_ else num(mat[[s_cols[k]]]),
				oil_absorption_ = num(mat[[o_cols[k]]])
			)
		})
		do.call(rbind, parts)
	}

	main_i <- which(grepl("^CIP", clean(r[[2]])))
	m <- r[main_i, ]
	var_m <- clean(m[[2]])
	d1 <- stack_block(
		m, clean(m[[1]]), var_m, var_m, NA_character_,
		c_cols = c(4, 5, 7, 8), s_cols = c(NA, NA, 12, 13), o_cols = c(16, 17, 19, 20)
	)

	hdr <- which(clean(r[[2]]) == "Control")[1]
	ctrl <- r[(hdr + 3L):nrow(r), ]
	vcode_c <- clean(ctrl[[3]])
	vname_c <- clean(ctrl[[4]])
	keep_c <- !is.na(vcode_c) | !is.na(vname_c)
	ctrl <- ctrl[keep_c, ]
	vcode_c <- vcode_c[keep_c]
	vname_c <- vname_c[keep_c]
	vname_c[is.na(vname_c)] <- vcode_c[is.na(vname_c)]
	d2 <- stack_block(
		ctrl, clean(ctrl[[1]]), vname_c, vcode_c, clean(ctrl[[2]]),
		c_cols = c(5, 6, 8, 9), s_cols = c(NA, NA, 12, 13), o_cols = c(16, 17, 19, 20)
	)

	d <- rbind(d1, d2)
	d <- d[!(is.na(d$chipping_color) & is.na(d$reducing_sugar_) & is.na(d$oil_absorption_)), ]
	d$crop <- "potato"
	d$country <- "Peru"
	d$plot_id <- as.character(seq_len(nrow(d)))
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d)
}
