# R script for "carob"
# license: GPL (>=3)

## REJECTED
# An economic study of 21 potato plots. None of the 163 variables gives the area of a plot or field,
# so the harvest, seed, manure, fertilizer, labour and costs cannot be expressed per ha.
# What is left (prices, spacing, wages, planting and harvest month) is too little to use.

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

issues <- "
	District centroids used for 21 plots in Pazos and Quilcas (geo_from_source = FALSE); no plot area to compute yield in kg/ha.
	No elemental N/P/K rates (guano and blended fertilizers are reported only in product kg without nutrient analysis).
"

notes <- "
	Measured total harvest is kept in kg because no plot area is recorded to convert to kg/ha.
	Mashua is not in values_crop, so its harvest is kept in mashua_harvest_; Pazos and Quilcas district centroids are estimated..
	Unit prices (PEN/kg) are mapped to crop_price (1st-grade sale price where single potato type), seed_price, and fertilizer_price; plant_spacing is mapped where a single potato type is planted.
	Not processed: Labor days/costs, pesticide applications, expected/historical harvests, 2nd/3rd grade prices, and remaining economic columns (of 163 total).
	Not processed: 02_Data_dictionary_costs.xlsx: codebook.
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
		response_vars = "harvest_improved_;harvest_native_;mashua_harvest_",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55
	)

	f <- ff[basename(ff) == "01_Data_ economic profitability.xlsx"]
	r <- carobiner::read.excel(f)
	num <- function(x) as.numeric(as.character(x))
	zona <- strsplit(trimws(as.character(r$Zona_de_estudio)), "\\s+")
	adm1 <- vapply(zona, `[`, "", 1)
	adm1[adm1 == "Junin"] <- "Junín"
	adm3 <- vapply(zona, `[`, "", 3)
	p_mej <- num(r$Precio_venta_KG1RA_PMEJ)
	p_nat <- num(r$Precio_venta_KG1RA_PNAT)
	crop_price <- ifelse(!is.na(p_mej) & is.na(p_nat), p_mej,
		ifelse(is.na(p_mej) & !is.na(p_nat), p_nat, NA_real_))
	sp_mej <- num(r$Precio_semilla_KG_PMEJ)
	sp_nat <- num(r$Precio_semilla_KG_PNAT)
	seed_price <- ifelse(!is.na(sp_mej) & is.na(sp_nat), sp_mej,
		ifelse(is.na(sp_mej) & !is.na(sp_nat), sp_nat, NA_real_))
	d_mej <- num(r$Distancia_entre_semillas_cm_PMEJ)
	d_nat <- num(r$Distancia_entre_semillas_cm_PNAT)
	plant_spacing <- ifelse(!is.na(d_mej) & is.na(d_nat), d_mej,
		ifelse(is.na(d_mej) & !is.na(d_nat), d_nat, NA_real_))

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
		plant_spacing = plant_spacing,
		currency = "PEN",
		crop_price = crop_price,
		seed_price = seed_price,
		fertilizer_price = num(r$Precio_fertilizante_balanceado_KG),
		age = num(r$Edad),
		farmer_gender = ifelse(r$Genero == "Femenino", "female", ifelse(r$Genero == "Masculino", "male", NA_character_)),
		interview_date = substr(as.character(r$Fecha_entrevista_M1), 1, 10),
		country = "Peru",
		adm1 = adm1,
		adm2 = vapply(zona, `[`, "", 2),
		adm3 = adm3,
		location = trimws(as.character(r$Sector)),
		on_farm = TRUE,
		is_survey = TRUE
	)
	# Pazos (Tayacaja, Huancavelica) and Quilcas (Huancayo, Junín) district centroids
	geo <- data.frame(
		adm3 = c("Pazos", "Quilcas"),
		latitude = c(-12.263, -11.933),
		longitude = c(-75.058, -75.260),
		geo_uncertainty = 5000,
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE, sort=FALSE)
	rownames(d) <- NULL
	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
