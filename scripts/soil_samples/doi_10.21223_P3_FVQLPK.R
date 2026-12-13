# R script for "carob"
# license: GPL (>=3)

## NOTES
# 297 topsoil samples (0-30 cm) collected across two agroecological zones of central Peru
# (Andean Highlands, n = 168: Junín, Pasco, Huancavelica; Amazon Rainforest / "Jungle",
# n = 129: Pasco, 250-1450 m a.s.l.) between 2024-04-01 and 2024-06-30 (Dataverse metadata).
# Targeted sampling of active agricultural plots (on_farm = TRUE): potato and starch corn
# fields in Highlands; coffee, cacao, and yellow corn fields in Rainforest (Pizarro et al.
# 2026, Remote Sensing 18(9):1331, doi:10.3390/rs18091331, Section 2.2).
# Wet-chemistry analyses performed at LABSAF, Estación Experimental Agraria Santa Ana
# (INIA-Peru, Huancayo, Junín; funded under INIA project CUI No. 2487112, MIDAGRI):
# Walkley-Black (OM), Olsen (P), ammonium acetate extraction (Ca, Mg, Na), granulometric
# analysis (Sand, Silt, Clay), and standard procedures for pH and EC (extraction ratio not stated).
# Absolute Vis-NIR diffuse reflectance spectra (04_SG_data.xlsx; Savitzky-Golay smoothed,
# window = 15, hsdar v0.5.1) fuse FieldSpec HandHeld (350-1050 nm, 1 nm step) and NeoSpectra
# Scanner FT-NIR (1350-2498 nm, 2.5-8.5 nm step; 952 wavelengths total, gap 1050-1350 nm) and
# are stored in the long table (record_id, wavelength, reflectance).
# UTM Easting/Northing coordinates (E, N) are projected from WGS84 / UTM zone 18S (EPSG:32718)
# to WGS84 lon/lat, matching the Dataverse geographic bounding box (-76.8 to -73.5 E, -13.8 to -10.0 N).
# Raw Zone values are "Highlands" and "Jungle" ("Rainforest" in 05_Data_dictionary_v2.xlsx);
# stored lowercase as "highlands" and "rainforest" in agroecological_zone_.

## ISSUES
# EC unit discrepancy: both 05_Data_dictionary_v2.xlsx and Table 2 of doi:10.3390/rs18091331
#   report EC in dS/m (= mS/cm) with these exact values (Highlands mean 7.76, median 5.22,
#   max 169.30; Rainforest mean 3.51, median 3.06), while Figure 6 of the paper labels the
#   panel "E.C (mS/mc)". Values are kept as published (0.95 to 169.30), though median EC > 3 dS/m
#   in humid rainforest soils (>2000 mm/yr rainfall) and 22.3 in acidic pH 4.4 soil strongly
#   suggests an upstream unit error (mS/m, i.e., divide by 100 to dS/m) that would require
#   contacting the authors to confirm.
# 20 samples have soil_P = 0 (likely below detection limit, triggering out-of-bounds < 0.01) and
#   17 samples have soil_P > 200 mg/kg (up to 368.57 mg/kg); kept as reported.
# Table 2 of doi:10.3390/rs18091331 confirms K is in mg/kg (matching the dictionary), whereas
#   the Results prose on p. 12 has a typo referring to K in cmol/kg.

## NEW
# agroecological_zone_: agroecological zone where the soil sample was collected ("highlands" or "rainforest").

## NOT PROCESSED
# 02_BD_data.xlsx (band depth B_350..B_2498) and 03_1D_data.xlsx (first derivative 1D_350..1D_2498):
#   mathematical transformations derived from the Savitzky-Golay smoothed reflectance in 04_SG_data.xlsx.
# 05_Data_dictionary_v2.xlsx: variable dictionary used for units and descriptions, not an observation table.


carob_script <- function(path) {

"
Replication Data for: Soil Properties and Vis–NIR Reflectance Dataset in Andean Highland and Rainforest Agroecosystems

This dataset corresponds to a study that evaluated the use of visible and near-infrared (Vis–NIR) spectroscopy combined with machine learning (ML) algorithms to predict soil fertility-related properties in two contrasting agroecological regions of Peru: the Highlands and the Rainforest. A total of 297 soil samples were analyzed using portable spectroradiometers covering a spectral range of 350–2500 nm. Spectral preprocessing techniques, including Savitzky–Golay smoothing, first derivative transformation, and band depth normalization, were applied.
"

	uri <- "doi:10.21223/P3/FVQLPK"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP; INIA; UNTRM",
		publication = "doi:10.3390/rs18091331",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_LLM = "Antigravity (Gemini)",
		carob_date = "2026-12-01",
		carob_completion = 100,
		carob_effort = 0.1
	)

	f <- ff[basename(ff) == "01_Soil Properties.xlsx"]
	r <- carobiner::read.excel(f)

	# UTM zone 18S (Central Peru: Pasco, Junin, Huancavelica) -> WGS84 lon/lat
	v <- terra::vect(as.matrix(r[, c("E", "N")]), crs = "EPSG:32718")
	ll <- terra::crds(terra::project(v, "EPSG:4326"))

	zone <- tolower(trimws(as.character(r$Zone)))
	zone[zone == "jungle"] <- "rainforest"

	d <- data.frame(
		record_id = as.integer(seq_len(nrow(r))),
		sample_id = as.character(r$Code),
		country = "Peru",
		agroecological_zone_ = zone,
		longitude = round(ll[, 1], 5),
		latitude = round(ll[, 2], 5),
		geo_from_source = TRUE,
		# Dataverse timePeriodCovered: 2024-04-01 to 2024-06-30
		soil_sample_date = "2024",
		# 0-30 cm topsoil (doi:10.3390/rs18091331, Section 2 and Section 2.8.2)
		depth_top = 0,
		depth_bottom = 30,
		# Exchangeable cations in cmol(+)/kg (ammonium acetate extraction, LABSAF-INIA)
		soil_Ca_exch = as.numeric(r$Ca),
		soil_Mg_exch = as.numeric(r$Mg),
		soil_Na_exch = as.numeric(r$Na),
		# Available P (Olsen) and K in mg/kg (LABSAF-INIA)
		soil_P = as.numeric(r$P),
		soil_P_method = "Olsen",
		soil_K = as.numeric(r$K),
		# Dictionary and Table 2 state dS/m (= mS/cm); see ## ISSUES regarding possible mS/m scale
		soil_EC = as.numeric(r$EC),
		soil_SOM = as.numeric(r$OM),
		soil_pH = as.numeric(r$pH),
		soil_sand = as.numeric(r$Sand),
		soil_clay = as.numeric(r$Clay),
		soil_silt = as.numeric(r$Silt),
		is_survey = TRUE,
		# Targeted sampling of active agricultural plots (doi:10.3390/rs18091331, Section 2.2)
		on_farm = TRUE
	)

	# Savitzky-Golay smoothed Vis-NIR reflectance spectra (350-1050 nm FieldSpec + 1350-2498 nm NeoSpectra)
	f1 <- ff[basename(ff) == "04_SG_data.xlsx"]
	r1 <- carobiner::read.excel(f1)
	wave <- as.numeric(sub("^SG_", "", names(r1)[-(1:4)]))
	rid <- d$record_id[match(as.character(r1$Code), d$sample_id)]
	dlong <- data.frame(
		record_id = rep(rid, each = length(wave)),
		wavelength = rep(wave, times = nrow(r1)),
		reflectance = as.vector(t(as.matrix(r1[, -(1:4)])))
	)

	# Analytical methods reported in doi:10.3390/rs18091331 (Section 2.2-2.4, LABSAF-INIA)
	soilmeta <- data.frame(
		variable = c("soil_SOM", "soil_P", "soil_Ca_exch", "soil_Mg_exch", "soil_Na_exch",
			"soil_sand", "soil_silt", "soil_clay", "reflectance"),
		method = c("Walkley-Black", "Olsen", "Ammonium Acetate", "Ammonium Acetate", "Ammonium Acetate",
			"granulometric analysis", "granulometric analysis", "granulometric analysis",
			"FieldSpec HandHeld (350-1050 nm) + NeoSpectra Scanner (1350-2498 nm), Savitzky-Golay smoothed (window=15)")
	)

	carobiner::write_files(path, meta, d, long = dlong, var_meta = soilmeta)
}
