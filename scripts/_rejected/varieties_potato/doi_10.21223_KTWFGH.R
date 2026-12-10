# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Observational survey lacking quantitative georeferences or sub-national location names (country-level Ecuador only), as well as dates and kg/ha yield.

## NOTES
# The 16 PVS/PVX/PVY/PLRV single-infection, co-infection, and clean-seed columns sum to 100% on every row; marginal total incidence (%) for each virus is computed by summing all compartments containing that virus and stored in long.
# median_yield is bags of 45.45 kg harvested per bag planted (yield_ratio_), not kg/ha.

## ISSUES
# Survey lacks sub-national locations, coordinates, dates, and kg/ha yield.
# Source has 184 rows across 181 IDs (two duplicate rows and one ID appearing twice with different values); each row keeps a distinct trial_id.

## NEW VARIABLES
# farm_type_: farmer typology code.
# seed_age_: years the seed lot was kept without renewal.
# yield_ratio_: 45.45 kg bags harvested per bag planted.
# clean_seed_: percent of seed lot free of PVS, PVX, PVY, and PLRV (%).
# disease values not yet in terminag: "Andean potato latent virus", "Andean potato mottle virus".

## NOT PROCESSED
# Seed_degeneration_in_a_Andean_highland_landscape.xlsx (Data): 11 multi-virus co-infection breakdown columns (perfour, persxy, persxl, perxyl, persyl, persx, persy, perxy, perxl, persl, peryl), summed into marginal per-virus disease_incidence in long.


carob_script <- function(path) {

"
Dataset for: Seed degeneration in a Andean highland landscape

Potato seed degeneration threatens productivity of small-scale potato producers in Ecuador. For this reason, two studies were carried out a socio-economical survey and a exploratory survey to identify the presence of viruses in the seed lots of small-scale potato farmers. This relates with internal report to understand potato seed degeneration in the Andes of Ecuador.
"

	uri <- "doi:10.21223/KTWFGH"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "disease_incidence",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Seed_degeneration_in_a_Andean_highland_landscape.xlsx"]
	r <- carobiner::read.excel(f, sheet="Data")
	d <- data.frame(
		record_id = seq_len(nrow(r)),
		hhid = as.character(r$ID),
		farm_type_ = as.character(r$farmtype),
		seed_age_ = trimws(as.character(r$timeclass)),
		yield_ratio_ = as.numeric(r$median_yield),
		clean_seed_ = as.numeric(r$perno_virus),
		crop = "potato",
		country = "Ecuador",
		on_farm = TRUE,
		is_survey = TRUE,
		stress = "disease"
	)
	d$trial_id <- paste0("Ecuador_seed_", d$hhid, "_", d$record_id)

	# Sum mutually exclusive single + co-infection compartments to get marginal virus incidence (%)
	vsum <- function(cols) rowSums(r[, cols, drop=FALSE], na.rm=TRUE)
	vspecs <- list(
		list("potato virus S", vsum(c("pers", "persx", "persy", "persl", "persxy", "persxl", "persyl", "perfour"))),
		list("potato virus X", vsum(c("perx", "persx", "perxy", "perxl", "persxy", "persxl", "perxyl", "perfour"))),
		list("potato virus Y", vsum(c("pery", "persy", "perxy", "peryl", "persxy", "persyl", "perxyl", "perfour"))),
		list("potato leafroll virus", vsum(c("perl", "persl", "perxl", "peryl", "persxl", "persyl", "perxyl", "perfour"))),
		list("Andean potato latent virus", as.numeric(r$peraplv)),
		list("Andean potato mottle virus", as.numeric(r$perapmov))
	)
	dlong <- do.call(rbind, lapply(seq_along(vspecs), function(i) {
		val <- vspecs[[i]][[2]]
		keep <- !is.na(val)
		data.frame(
			record_id = d$record_id[keep],
			order = i,
			disease = vspecs[[i]][[1]],
			disease_incidence = as.character(round(val[keep], 4))
		)
	}))

	carobiner::write_files(path, meta, d, long=dlong)
}
