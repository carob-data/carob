# Tier 3 Carob collection: AfSIS Phase 1 Diagnostic (Nutrient Omission) Trials
# license: GPL (>=3)
#
# Combines Tier 2 Carob data (data/compiled/) into a standalone,
# analysis-ready dataset of AfSIS Phase 1 multi-location nutrient omission trials
# across 11 sentinel sites in 5 countries (Kenya, Malawi, Mali, Nigeria, Tanzania),
# enriched with field-level lab wet-chemistry topsoil (0-20 cm) and subsoil (20-50 cm)
# from soil_samples/doi_10.7910_DVN_C6DIIC.
#
# Discovery is driven by the `related_to` metadata field (`role:dataset_id`).
#
# Known join limitations (documented from raw audit):
# - Sidindi LR2010 (doi_10.25502_20180814_1446_HJ): FieldID uses "Sidi2010a..." while
#   C6DIIC wetchem uses "Sidi10LR..."; these are matched with links/afsis_diagnostic_trials.csv
# - Koloko (1154_HJ) and Kontela (1219_HJ): IITA field files number fields sequentially
#   across the site whereas C6DIIC re-numbered fields 1..2 within clusters; not joined at
#   field level here to avoid mismatches.
# - Pampaida (1415_HJ): C6DIIC wetchem has blank FieldID/Cluster/Field; cannot join at
#   field level.
#
# dataset_id and record_id together identify a record (as in the Tier 1 and Tier 2 data)

build_afsis_diagnostic_trials <- function(path = ".") {

	soil_id <- "doi_10.7910_DVN_C6DIIC"

	# 1. Tier 2 data: agronomy datasets that are linked to the AfSIS wetchem soil dataset, and that soil dataset
	agro <- carobiner::get_tier2(path, "agronomy", related_to = paste0("soil:", soil_id))
	soil <- carobiner::get_tier2(path, "soil_samples", dataset_id = soil_id)
	d <- agro$wide
	s <- soil$wide

	related <- carobiner::get_related(agro$meta, "soil")
	links <- utils::read.csv(file.path(path, "tier3", "links", "afsis_diagnostic_trials.csv"))

	soilvars <- c("soil_pH", "soil_EC", "soil_Al", "soil_B", "soil_Ca", "soil_Cu", "soil_Fe",
		"soil_K", "soil_Mg", "soil_Mn", "soil_Na", "soil_P", "soil_S", "soil_Zn",
		"soil_ex_acidity", "soil_PSI", "soil_Na_exch", "soil_Ca_exch", "soil_Mg_exch",
		"soil_K_exch", "soil_clay", "soil_silt", "soil_sand", "soil_C_total",
		"soil_SOC", "soil_N_total")
	soilvars <- intersect(soilvars, names(s))

	# 2. Add the mean topsoil (0-20 cm) wet chemistry of each field (trial_id)
	d <- carobiner::enrich(d, s[s$depth_top %in% 0, ], by = "trial_id",
		vars = c(soilvars, "depth_top", "depth_bottom"),
		related = related, links = links, fun = mean, source = "soil_dataset_id")

	# the yield data of C6DIIC already have soil data from the same source
	d$soil_dataset_id[d$dataset_id == soil_id & !is.na(d$soil_pH)] <- soil_id
	d$soil_P_method <- ifelse(is.na(d$soil_P), NA, "Mehlich3")

	# 3. The subsoil (20-50 cm) samples are long records, linked by trial_id
	dlong <- carobiner::enrich_long(d, s[s$depth_top %in% 20, ], by = "trial_id",
		vars = c("sample_id", "depth_top", "depth_bottom", soilvars),
		related = related, links = links, source = "soil_dataset_id")

	# 4. Write Tier 3 standalone outputs + combined provenance metadata
	out_dir <- file.path(path, "data", "tier3")
	dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
	data.table::fwrite(d, file.path(out_dir, "afsis_diagnostic_trials.csv"), row.names = FALSE)
	if (!is.null(dlong)) {
		data.table::fwrite(dlong, file.path(out_dir, "afsis_diagnostic_trials_long.csv"), row.names = FALSE)
	}
	all_meta <- carobiner::bindr(agro$meta, soil$meta)
	data.table::fwrite(all_meta, file.path(out_dir, "afsis_diagnostic_trials_sources_meta.csv"), row.names = FALSE)

	cat("=== Tier 3: afsis_diagnostic_trials ===\n")
	cat(sprintf("Total rows: %d | Unique trials (dataset_id x trial_id): %d | Countries: %s\n",
		nrow(d), nrow(unique(d[, c("dataset_id", "trial_id")])),
		paste(sort(unique(d$country)), collapse = ", ")))
	cat(sprintf("Rows with topsoil wet-chemistry: %d (%.1f%%)\n",
		sum(!is.na(d$soil_pH)), 100 * mean(!is.na(d$soil_pH))))
	cat(sprintf("Subsoil long rows matched: %d\n", if (is.null(dlong)) 0L else nrow(dlong)))

	invisible(list(wide = d, long = dlong, sources_meta = all_meta))
}

if (sys.nframe() == 0L) {
	args <- commandArgs(trailingOnly = TRUE)
	p <- if (length(args) > 0L) args[1] else "."
	build_afsis_diagnostic_trials(p)
}
