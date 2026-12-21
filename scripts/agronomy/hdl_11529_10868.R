# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Conservation agriculture involves reduced tillage, diversification of plant associations, and retention of crop residues to maintain soil cover. However, there is knowledge gap on the appropriate rate of application and interactive effect of residues and nitrogen as in some situations cases of nitrogen lock-up have been reported. This present data set addresses the effects of different nitrogen and residue levels on maize productivity, soil temperature, soil moisture and soil structure in contrasting soil types over 6 seasons. The trials were set across southern Africa i.e. Malawi, Mozambique, Zambia and Zimbabwe. The treatments were as follows: Main treatments: 1. Conventional tillage 2. No-tillage, 0 t/ha residues 3. No-tillage, 2 t/ha residues 4. No-tillage, 4 t/ha residues 5. No-tillage, 6 t/ha residues 6. No-tillage, 8 t/ha residues, Subtreatments: 1. 0 N 2. 30N (200 kg/ha Compound D - 46 kg/ha AN 3. 90N (200 kg/ha Compound D -220 kg/ha AN) The measured attributes are as follows: 1. Maize and grain yields 2. Soil profile temperature 3. Soil profile moisture 4. Normalized difference vegetation index (NDVI)"

issues <- "
	Subtreatment 0 (228 rows at Makoholi 2009, MFTC, Monze, SRS) has no documented fertilizer rates; N, P, K set to NA.
	Two Makoholi 2012 rows have missing grain yield (biomass 36-45 kg/ha); kept as NA.
	Ten duplicate site-season-treatment-replicate keys exist with distinct yields (including Makoholi 2009 rep 3); kept as reported.
"

notes <- "
	Fixed Monze 2011 country typo (Zimbabwe -> Zambia) and merged Monze/MFTC site names; coordinates from other CIMMYT CA trials (geo_from_source = FALSE).
	Mapped Season to harvest_date (YYYY) and Season - 1 to planting_date (southern Africa rainy season).
	Mapped Biomass (kg/ha) to y_residue (below grain yield in 52% of rows; moisture basis unstated).
	MISSING: yield_moisture.
	NOT PROCESSED: Core yield kg/ha) (704 non-NA rows; unclear subsample basis), SPAD_Chloropyll, NDVI, Top Soil Moisture, Top Soil Temperature, and AggregateDistribution&Stability sheets.
"

	uri <- "hdl:11529/10868"
	group <- "agronomy"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;land_prep_method;residue_prevcrop_used",
		response_vars = "yield;y_residue",
		carob_completion = 100,
		carob_contributor = "Mitchelle Njukuya",
		carob_effort = NA,
		carob_date = "2025-08-29",
		design = NA
	)

	f <- ff[basename(ff) == "Residue Level Trial.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Yield data", na = "-")

	d <- data.frame(
		Site = r$Site,
		country = ifelse(r$Site %in% c("Monze", "MFTC"), "Zambia", r$Country),
		crop = "maize",
		yield_part = "grain",
		rep = as.integer(r$Replicate),
		treatment = paste0("T", r$Treatment, "_S", r$subtreatment),
		land_prep_method = ifelse(r$Treatment == 1, "conventional", "none"),
		residue_prevcrop_used = r$Treatment > 2,
		residue_prevcrop = c(NA, 0, 2000, 4000, 6000, 8000)[r$Treatment],
		trial_id = paste(ifelse(r$Site == "Monze", "MFTC", r$Site), r$Season, sep = "_"),
		planting_date = as.character(r$Season - 1L),
		harvest_date = as.character(r$Season),
		yield = as.numeric(r[["Grain (kg/ha)"]]),
		y_residue = as.numeric(r[["Biomass (kg/ha)"]]),
		fertilizer_used = ifelse(r$subtreatment == 1, FALSE, ifelse(r$subtreatment %in% c(2, 3), TRUE, NA)),
		fertilizer_type = ifelse(r$subtreatment == 1, "none", ifelse(r$subtreatment %in% c(2, 3), "D-compound;AN", NA_character_)),
		N_fertilizer = ifelse(r$subtreatment == 1, 0, ifelse(r$subtreatment == 2, 29.64, ifelse(r$subtreatment == 3, 89.9, NA_real_))),
		P_fertilizer = ifelse(r$subtreatment == 1, 0, ifelse(r$subtreatment %in% c(2, 3), 12.227, NA_real_)),
		K_fertilizer = ifelse(r$subtreatment == 1, 0, ifelse(r$subtreatment %in% c(2, 3), 11.617, NA_real_)),
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = FALSE,
		yield_isfresh = NA
	)

	# site names and coordinates from companion CIMMYT southern Africa CA trials
	sites <- data.frame(
		Site = c("DTC", "UZ", "SRS", "Makoholi", "Chitedze", "Monze", "MFTC"),
		location = c(
			"Domboshava Training Center", "University of Zimbabwe", "Sussundenga Research Station",
			"Makoholi", "Chitedze", "Monze Farmers Training Center", "Monze Farmers Training Center"
		),
		longitude = c(31.1337, 31.0530, 33.2416, 30.7833, 33.6540, 27.4414, 27.4414),
		latitude = c(-17.6091, -17.7840, -19.3169, -19.8333, -13.9732, -16.2402, -16.2402),
		geo_from_source = FALSE
	)
	d <- merge(d, sites, by = "Site", all.x = TRUE)
	d$Site <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
