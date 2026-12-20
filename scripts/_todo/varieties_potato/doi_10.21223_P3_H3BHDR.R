# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# environment_: lowland winter, lowland spring, highland dry, or highland rain.
# check_role_: control class on the check block (High or Low).

carob_script <- function(path) {

"
Dataset for: Standard Evaluation Trial  to Assessing solid content of tuber

The primary objective of evaluating post-harvest traits is to obtain information about the potential or aptitude of intermediate and advanced clones for diverse end-uses, ranging from fresh consumption to processed products. The interpretation of these evaluations provides important information to guide potato breeding and selection programs, as well as for the recommendation of varieties for specific uses. Therefore, CIP has adopted standard procedures for determining: specific gravity and dry matter content.
These procedures serve for the evaluation of advanced clonal selections and may be adapted for the determination of parental value for post-harvest parameters. The experimental design is an RCBD with at least two replications. Each plot consists of 2 rows with 10 plants/row. Cultural management of the experimental area should be like that practiced locally for commercial potato production and/or as required for each experimental site. Assessing the solid content of tuber were conducted for 319 clones in 6 sets. The dry matter content and specific gravity were evaluated in 2 different environments: Lowland tropic (winter or spring) and highland tropic (dry or rain).
"

	issues <- "
	No site names or coordinates linked to lowland/highland environments.
	No yield, fertilizer, irrigation, planting/harvest dates, or row spacing to compute plot area.
	"

	notes <- "
	Two blocks in sheet Solid: 319 clones and a shifted control-variety block at the bottom (parsed separately).
	Unnamed Set 1-2 control rows (no CIP number or cultivar name) and AVG / closing Dry Matter % summary columns are omitted.
	Not processed: Primary Trait, AVG columns, and closing Dry Matter % summary column in Solid.xls.
	Not processed: Data_Dictionary.xls: codebook.
	"

	uri <- "doi:10.21223/P3/H3BHDR"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=4,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "Randomized Complete Block Design (RCBD)",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;specific_gravity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Solid.xls"]
	r <- carobiner::read.excel(f, sheet="Solid", col_names=FALSE, col_types="text", .name_repair="minimal")
	clean <- function(x) {
		x <- gsub("\u00a0", " ", as.character(x), fixed=TRUE)
		x <- trimws(x)
		x[!nzchar(x)] <- NA_character_
		x
	}
	num <- function(x) {
		x <- clean(x)
		x[x %in% c("Pend", "NA", "-")] <- NA_character_
		as.numeric(x)
	}
	stack_block <- function(mat, set, variety, variety_code, check_role, dm_cols, sg_cols) {
		envs <- c("lowland winter", "lowland spring", "highland dry", "highland rain")
		parts <- lapply(seq_along(envs), function(k) {
			data.frame(
				trial_id = paste0("set", set, "_", gsub(" ", "_", envs[k])),
				country = "Peru",
				crop = "potato",
				variety = variety,
				variety_code = variety_code,
				treatment = variety,
				check_role_ = check_role,
				environment_ = envs[k],
				yield_moisture = 100 - num(mat[[dm_cols[k]]]),
				specific_gravity = num(mat[[sg_cols[k]]]),
				on_farm = FALSE,
				is_survey = FALSE,
				geo_from_source = FALSE
			)
		})
		do.call(rbind, parts)
	}

	main_i <- which(grepl("^CIP[0-9]", clean(r[[2]])))
	m <- r[main_i, ]
	clone_m <- clean(m[[2]])
	d1 <- stack_block(
		m, clean(m[[1]]), clone_m, clone_m, NA_character_,
		dm_cols = c(4, 5, 7, 8), sg_cols = c(11, 12, 14, 15)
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
		dm_cols = c(5, 6, 8, 9), sg_cols = c(12, 13, 15, 16)
	)

	d <- rbind(d1, d2)
	d <- d[!(is.na(d$yield_moisture) & is.na(d$specific_gravity)), ]
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
