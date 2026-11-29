# Tier 2 Carob collection: AfSIS Phase 1 Diagnostic (Nutrient Omission) Trials
# license: GPL (>=3)
#
# Combines standardized Tier 1 Carob outputs (data/clean/) into a standalone,
# analysis-ready dataset of AfSIS Phase 1 multi-location nutrient omission trials
# across 11 sentinel sites in 5 countries (Kenya, Malawi, Mali, Nigeria, Tanzania),
# enriched with field-level lab wet-chemistry topsoil (0-20 cm) and subsoil (20-50 cm)
# from soil_samples/doi_10.7910_DVN_C6DIIC.
#
# Discovery is driven by the `related_to` Tier 1 metadata field (`role:dataset_id`).
#
# Known Tier 2 join limitations (documented from raw audit):
# - Sidindi LR2010 (doi_10.25502_20180814_1446_HJ): FieldID uses "Sidi2010a..." while
#   C6DIIC wetchem uses "Sidi10LR..."; normalized here before joining (28/31 fields match).
# - Koloko (1154_HJ) and Kontela (1219_HJ): IITA field files number fields sequentially
#   across the site whereas C6DIIC re-numbered fields 1..2 within clusters; not joined at
#   field level here to avoid mismatches.
# - Pampaida (1415_HJ): C6DIIC wetchem has blank FieldID/Cluster/Field; cannot join at
#   field level.

build_afsis_diagnostic_trials <- function(path = ".") {

	soil_id <- "doi_10.7910_DVN_C6DIIC"
	soil_tag <- paste0("soil:", soil_id)

	# 1. Discover Tier 1 agronomy datasets linked to the AfSIS wetchem soil dataset via `related_to`
	meta_files <- list.files(
		file.path(path, "data", "clean", "agronomy"),
		pattern = "_meta\\.csv$", full.names = TRUE
	)
	meta_list <- lapply(meta_files, function(f) {
		m <- utils::read.csv(f, stringsAsFactors = FALSE)
		if ("related_to" %in% names(m) && !is.na(m$related_to[1])) {
			roles <- trimws(unlist(strsplit(m$related_to[1], ";", fixed = TRUE)))
			if (soil_tag %in% roles) return(m)
		}
		NULL
	})
	meta_list <- Filter(Negate(is.null), meta_list)
	if (length(meta_list) == 0L) {
		stop("No Tier 1 agronomy datasets found with related_to containing '", soil_tag, "'")
	}
	agro_meta <- do.call(carobiner::bindr, meta_list)
	agro_ids <- sort(unique(agro_meta$dataset_id))

	# 2. Read and combine all discovered Tier 1 AfSIS agronomy tables
	agro_tables <- lapply(agro_ids, function(id) {
		f <- file.path(path, "data", "clean", "agronomy", paste0(id, ".csv"))
		if (!file.exists(f)) stop("Missing Tier 1 clean file: ", f)
		utils::read.csv(f, stringsAsFactors = FALSE)
	})
	d <- do.call(carobiner::bindr, agro_tables)
	d$record_id <- seq_len(nrow(d))

	# 3. Read Tier 1 AfSIS soil wet-chemistry table
	f_soil <- file.path(path, "data", "clean", "soil_samples", paste0(soil_id, ".csv"))
	f_soil_meta <- file.path(path, "data", "clean", "soil_samples", paste0(soil_id, "_meta.csv"))
	if (!file.exists(f_soil)) stop("Missing Tier 1 soil file: ", f_soil)
	s <- utils::read.csv(f_soil, stringsAsFactors = FALSE)
	s_meta <- utils::read.csv(f_soil_meta, stringsAsFactors = FALSE)

	soil_num_cols <- intersect(
		c("soil_pH", "soil_EC", "soil_Al", "soil_B", "soil_Ca", "soil_Cu", "soil_Fe",
		  "soil_K", "soil_Mg", "soil_Mn", "soil_Na", "soil_P", "soil_S", "soil_Zn",
		  "soil_ex_acidity", "soil_PSI", "soil_Na_exch", "soil_Ca_exch", "soil_Mg_exch",
		  "soil_K_exch", "soil_clay", "soil_silt", "soil_sand", "soil_C_total",
		  "soil_SOC", "soil_N_total"),
		names(s)
	)

	# Aggregate topsoil (0-20 cm) wet chemistry per FieldID (trial_id)
	s_top <- s[!is.na(s$depth_top) & s$depth_top == 0 & !is.na(s$trial_id) & nzchar(s$trial_id), ]
	s_top_agg <- stats::aggregate(
		s_top[, soil_num_cols, drop = FALSE],
		by = list(soil_join_id = trimws(s_top$trial_id)),
		FUN = function(x) {
			x <- x[!is.na(x)]
			if (length(x) == 0L) NA_real_ else mean(x)
		}
	)

	# 4. Normalize join key for known cross-release ID mismatch (Sidindi LR2010: Sidi2010a -> Sidi10LR)
	d$soil_join_id <- trimws(as.character(d$trial_id))
	i_sidi <- d$dataset_id == "doi_10.25502_20180814_1446_HJ"
	d$soil_join_id[i_sidi] <- sub("^Sidi2010a", "Sidi10LR", d$soil_join_id[i_sidi])

	# Left-join topsoil wetchem onto rows lacking lab soil chemistry (preserving C6DIIC's existing values)
	m <- match(d$soil_join_id, s_top_agg$soil_join_id)
	has_match <- !is.na(m)
	already_c6 <- d$dataset_id == soil_id

	for (col in soil_num_cols) {
		if (!(col %in% names(d))) d[[col]] <- NA_real_
		fill <- has_match & is.na(d[[col]])
		d[[col]][fill] <- s_top_agg[[col]][m[fill]]
	}
	if (!("soil_P_method" %in% names(d))) d$soil_P_method <- NA_character_
	d$soil_P_method[has_match & is.na(d$soil_P_method) & !is.na(d$soil_P)] <- "Mehlich3"
	if (!("depth_top" %in% names(d))) d$depth_top <- NA_real_
	if (!("depth_bottom" %in% names(d))) d$depth_bottom <- NA_real_
	d$depth_top[has_match & is.na(d$depth_top)] <- 0
	d$depth_bottom[has_match & is.na(d$depth_bottom)] <- 20

	# Track soil provenance explicitly
	d$soil_dataset_id <- ifelse(already_c6 & !is.na(d$soil_pH), soil_id,
	                     ifelse(has_match, soil_id, NA_character_))

	# 5. Build long table for matching subsoil (20-50 cm) samples linked by trial_id
	s_sub <- s[!is.na(s$depth_top) & s$depth_top == 20 & !is.na(s$trial_id) & nzchar(s$trial_id), ]
	valid_join <- unique(d[, c("dataset_id", "trial_id", "soil_join_id")])
	dlong <- merge(
		valid_join,
		s_sub[, c("sample_id", "trial_id", "depth_top", "depth_bottom", soil_num_cols)],
		by.x = "soil_join_id", by.y = "trial_id"
	)
	dlong$soil_join_id <- NULL
	if (nrow(dlong) > 0L) {
		dlong$soil_dataset_id <- soil_id
	} else {
		dlong <- NULL
	}

	d$soil_join_id <- NULL

	# 6. Write Tier 2 standalone outputs + combined provenance metadata
	out_dir <- file.path(path, "data", "tier2")
	dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
	data.table::fwrite(d, file.path(out_dir, "afsis_diagnostic_trials.csv"), row.names = FALSE)
	if (!is.null(dlong)) {
		data.table::fwrite(dlong, file.path(out_dir, "afsis_diagnostic_trials_long.csv"), row.names = FALSE)
	}
	all_meta <- carobiner::bindr(agro_meta, s_meta)
	data.table::fwrite(all_meta, file.path(out_dir, "afsis_diagnostic_trials_sources_meta.csv"), row.names = FALSE)

	# 7. Print summary diagnostics
	by_ds <- stats::aggregate(
		cbind(rows = !is.na(yield), with_soil = !is.na(soil_pH)) ~ dataset_id,
		data = d, FUN = sum
	)
	cat("=== Tier 2: afsis_diagnostic_trials ===\n")
	cat(sprintf("Total rows: %d | Unique trials (dataset_id x trial_id): %d | Countries: %s\n",
		nrow(d), nrow(unique(d[, c("dataset_id", "trial_id")])),
		paste(sort(unique(d$country)), collapse = ", ")))
	cat(sprintf("Rows with topsoil wet-chemistry: %d (%.1f%%)\n",
		sum(!is.na(d$soil_pH)), 100 * mean(!is.na(d$soil_pH))))
	cat(sprintf("Subsoil long rows matched: %d\n\n", if (is.null(dlong)) 0L else nrow(dlong)))
	print(by_ds, row.names = FALSE)

	invisible(list(wide = d, long = dlong, sources_meta = all_meta))
}

if (sys.nframe() == 0L) {
	args <- commandArgs(trailingOnly = TRUE)
	p <- if (length(args) > 0L) args[1] else "."
	build_afsis_diagnostic_trials(p)
}
