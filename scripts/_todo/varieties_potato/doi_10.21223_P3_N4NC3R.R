# R script for "carob"
# license: GPL (>=3)

## NOTES
# Measured total harvest is kept in kg because no plot area is recorded to convert to kg/ha.
# Mashua is not in values_crop, so its harvest is kept in mashua_harvest_.

## ISSUES
# No coordinates (Pazos and Quilcas districts need georeferencing).
# No elemental N/P/K rates (guano and blended fertilizers are reported only in product kg without nutrient analysis).

## NOT PROCESSED
# Prices, labor, pesticide applications, expected/historical harvests, seed quantities, and other economic columns (of 163 total).
# 02_Data_dictionary_costs.xlsx: codebook.

## NEW VARIABLES
# harvest_improved_: measured improved-potato harvest (kg).
# harvest_native_: measured native-potato harvest (kg).
# mashua_harvest_: measured mashua harvest (kg).
# variety_improved_: improved potato varieties planted (Variedad_PMEJ).
# variety_native_: native potato varieties planted (Variedad_PNAT).

carob_script <- function(path) {

"
Dataset for: Exploratory field study of economic profitability among native potato and mashua producers: plot-level data.

This dataset comes from an exploratory field study with 21 farmers in the districts of Pazos (Huancavelica) and Quilcas (Junín), Peru. Semi-structured interviews were conducted with 11 farmers in Pazos and 10 farmers in Quilcas to capture and compare information on production costs and revenues for two groups of target plots with specific cropping combinations: (a) plots with improved potato varieties and (b) plots with native potato varieties grown with mashua. The data are provided at plot level.
"

	uri <- "doi:10.21223/P3/N4NC3R"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "harvest_improved_",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 35,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_Data_ economic profitability.xlsx"]
	r <- carobiner::read.excel(f)
	num <- function(x) as.numeric(as.character(x))
	zona <- strsplit(trimws(as.character(r$Zona_de_estudio)), "\\s+")
	adm1 <- vapply(zona, `[`, "", 1)
	adm1[adm1 == "Junin"] <- "Junín"
	d <- data.frame(
		trial_id = "Pazos_Quilcas",
		hhid = as.character(r$ID_Agricultor),
		plot_id = as.character(r$ID_Parcela),
		crop = "potato",
		variety_improved_ = trimws(as.character(r$Variedad_PMEJ)),
		variety_native_ = trimws(as.character(r$Variedad_PNAT)),
		harvest_improved_ = num(r$Cantidad_cosecha_medida_TOTAL_KG_PMEJ),
		harvest_native_ = num(r$Cantidad_cosecha_medida_TOTAL_KG_PNAT),
		mashua_harvest_ = num(r$Cantidad_cosecha_medida_TOTAL_KG_MASH),
		age = num(r$Edad),
		farmer_gender = ifelse(r$Genero == "Femenino", "female", ifelse(r$Genero == "Masculino", "male", NA_character_)),
		interview_date = substr(as.character(r$Fecha_entrevista_M1), 1, 10),
		country = "Peru",
		adm1 = adm1,
		adm2 = vapply(zona, `[`, "", 2),
		adm3 = vapply(zona, `[`, "", 3),
		location = trimws(as.character(r$Sector)),
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)
	carobiner::write_files(path, meta, d)
}
