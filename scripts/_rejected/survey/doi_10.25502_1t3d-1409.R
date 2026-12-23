# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Modeled CCAFS Mitigation Options Tool (MOT) GHG emission outputs (not measured fluxes); remaining inputs contain gridded/constant soil and manure values (18,222.22 kg/ha on all 4,724 non-NA rows) and unstandardizable low yields (likely kg/plot without plot area).

carob_script <- function(path) {

"
Quantification of Food Systems Greenhouse Gas Emissions in Kenya: A Bottom-Up Approach.

The CGIAR Initiative on Low-Emission Food Systems, also known as Mitigate+, works closely with key actors in the target countries so that they are equipped with the knowledge, information, and tools they need to make robust evidence-based decisions as they confront challenges in food system discourse, policy development, and implementation to reduce greenhouse gas emissions.
"

issues <- "
	Yield values are unusually low (median maize 162, beans 22.5, chickpeas 8.1) and appear to be per-plot harvests in kg (multiples of 90 kg bags), but plot area is absent; kept as reported pending verification.
	Soil properties (Organic_C, N_Content, pH, Bulk_density) are gridded values repeated across 189 rounded 0.1-degree coordinates, and cattle manure Amount2 is constant (18,222.22 kg/ha) across all 4,724 non-NA rows.
	Compound NPK grade (Type8) is unstated, so P_fertilizer and K_fertilizer are computed only for plots without Compound NPK.
"

notes <- "
	Modeled CCAFS Mitigation Options Tool (MOT) GHG emission outputs (Total_CO2, Total_CH4, Total_N2O, Total_GHGE, SOC_*) are excluded because Carob stores measured data only and their units (kg CO2eq/ha) differ from measured daily fluxes.
	soil_N is converted from N_Content (%) to mg/kg (* 10000); P_fertilizer is computed from DAP (Amount5 * 0.201) when Compound NPK is absent.
	NOT PROCESSED: data-dictionary.csv (metadata), farm energy/fuel columns, and all modeled MOT GHG/SOC/NUE output columns.
"

	uri <- "doi:10.25502/1t3d-1409"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; CIMMYT",
		publication = NA,
		project = "Mitigate+",
		carob_date = "2026-04-18",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 80
	)

	f2 <- ff[basename(ff) == "quantification-of-food-systems-greenhouse-gas-emissions-in-kenya.csv"]
	r2 <- read.csv(f2, na = "")

	# Clean OM_type from Type2 (cattle farmyard manure) and Type3 (green manure)
	om_type <- apply(cbind(
		ifelse(grepl("Farmyard manure", r2$Type2), "farmyard manure", NA_character_),
		ifelse(!is.na(r2$Type3), tolower(trimws(r2$Type3)), NA_character_)
	), 1, function(v) {
		v <- unique(na.omit(v))
		if (length(v) == 0) NA_character_ else paste(v, collapse = ";")
	})

	# Clean fertilizer_type from Type4..Type8
	ft_map <- c(
		"Urea" = "urea",
		"Diammonium phosphate" = "DAP",
		"Calcium ammonium nitrate" = "CAN",
		"Calcium nitrate" = "CN",
		"Compound NPK" = "NPK"
	)
	fert_type <- apply(r2[, c("Type4", "Type5", "Type6", "Type7", "Type8")], 1, function(v) {
		v <- unname(ft_map[trimws(as.character(v))])
		v <- unique(na.omit(v))
		if (length(v) == 0) NA_character_ else paste(v, collapse = ";")
	})

	om_cols <- c("Amount2", "Amount3")
	om_amt <- ifelse(rowSums(!is.na(r2[, om_cols])) == 0, NA_real_, rowSums(r2[, om_cols], na.rm = TRUE))
	f_cols <- c("Amount4", "Amount5", "Amount6", "Amount7", "Amount8")
	fert_amt <- ifelse(rowSums(!is.na(r2[, f_cols])) == 0, NA_real_, rowSums(r2[, f_cols], na.rm = TRUE))

	has_npk <- !is.na(r2$Amount8) & r2$Amount8 > 0
	dap_amt <- ifelse(is.na(r2$Amount5), 0, as.numeric(r2$Amount5))

	d <- data.frame(
		hhid = as.character(r2$ID),
		record_id = as.integer(r2$ID),
		country = r2$Country,
		adm1 = carobiner::fix_name(r2$State, "title"),
		location = carobiner::fix_name(r2$District, "title"),
		longitude = as.numeric(r2$Longitude),
		latitude = as.numeric(r2$Latitude),
		soil_texture = ifelse(grepl("medium", r2$Type), "medium",
		               ifelse(grepl("clay", r2$Type), "clay", "sand")),
		soil_SOC = as.numeric(r2$Organic_C),
		soil_N = as.numeric(r2$N_Content) * 10000, # % -> mg/kg
		soil_pH = as.numeric(r2$pH),
		soil_bd = as.numeric(r2$Bulk_density),
		crop = carobiner::replace_values(
			tolower(trimws(r2$Crop)),
			c("cow peas, dry", "other legume", "beans, dry", "chick peas", "other"),
			c("cowpea", "legume", "common bean", "chickpea", "unknown"),
			must_have = FALSE
		),
		yield = as.numeric(r2$Yield),
		previous_crop_burnt = ifelse(grepl("no information", tolower(r2$Residue)), NA, grepl("burned", tolower(r2$Residue))),
		harvest_days = as.numeric(r2$Crop_duration),
		land_prep_method = ifelse(grepl("Conventional", r2$Tillage), "conventional", tolower(trimws(r2$Tillage))),
		OM_used = grepl("Incorporated", r2$Manure) | !is.na(om_type),
		OM_type = om_type,
		OM_amount = om_amt,
		fertilizer_type = fert_type,
		fertilizer_amount = fert_amt,
		N_fertilizer = as.numeric(r2$Total_N_applied),
		P_fertilizer = ifelse(has_npk, NA_real_, dap_amt * 0.201),
		K_fertilizer = ifelse(has_npk, NA_real_, 0),
		trial_id = paste(r2$State, r2$Climate, seq_len(nrow(r2)), sep = "-"),
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = TRUE,
		yield_isfresh = TRUE
	)

	d$yield_part <- ifelse(d$crop %in% c("maize", "rice"), "grain",
	                ifelse(d$crop %in% c("common bean", "cowpea", "chickpea", "soybean", "legume"), "seed",
	                ifelse(d$crop == "potato", "tubers", "none")))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
