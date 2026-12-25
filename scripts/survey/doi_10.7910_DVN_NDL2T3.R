# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# planting_timing: sowing time relative to the recommended period (optimal, not optimal)
# land_leveled: was the land leveled before planting?
# bird_control_times: number of times that birds were scared off the field during the season

carob_script <- function(path) {

"
Current rice management  practices in Nigeria, West Africa

This database provides a comprehensive, field-level record of rice management practices currently used by farmers in Nigeria, covering the entire production cycle from land preparation to harvest. For each plot, it documents land preparation and leveling, number and method of tillage, variety and seed source, planting date and adherence to optimum sowing windows, quantity of seed applied, and crop establishment method. It further details nutrient management including organic inputs, number and timing of inorganic fertilizer applications, and the quantities of nitrogen (N), potassium (K₂O), and phosphorus (P₂O₅) applied as well as weed, pest, and disease control measures (number of weedings, herbicide and insecticide use, number of insecticide, disease, and bird control interventions). Additional variables include crop duration and precise timing of fertilizer operations. This dataset offers a robust foundation for yield-gap analysis, nutrient-use efficiency and management practices assessments aimed at improving rice productivity and sustainability in Nigeria.
"

issues <- "
	The columns for P2O5 and K2O appear to be switched, and to have elemental P and K, for all records but 78 in Kano. The data provider should confirm this. See the comment in the code.
	123 farmers did not use organic inputs, but an amount (6 to 8132 kg/ha) was given for them. OM_amount is NA for these.
	177 of the 277 'dry season' fields were planted between May and August, in the rainy season. Kept as reported.
	28 fields were planted in 2020 or 2021, while the survey was at the end of 2022 and in January 2023; the year may be wrong. Four fields planted from October to December 2022 would have been harvested after the interview. Kept as reported.
	The yield is less than 150 kg/ha for 13 fields. Kept as reported.
	Tillage method 'mechanical' (92 records) is not clear: the dictionary says 'mechanical using some tools'.
"

notes <- "
	The household barcode is used for two or three records for 95 farmers, but these differ in age, education, location or state, so they are not the same farmer. A suffix was added to make hhid unique.
	Many of the barcodes are also in doi_10.7910_DVN_VRLH8P, but for other farmers (age and state differ), so hhid cannot be used to merge these datasets.
	A trial_id is a farmer.
	Yield is adjusted to 14% moisture (dictionary).
	Crop duration is the number of days from sowing to harvest (dictionary). harvest_date was computed from it.
	A second fertilizer date is given for the 181 fields that were fertilized once or never; only as many dates as applications were used. The date of the third application (49 fields) is not in the source.
	Number of disease control is the number of times a pesticide was used against diseases, stored as fungicide_times.
	NOT PROCESSED
	Land preparation (yes/no): contradicts the number of tillage operations (87 of the 89 fields without land preparation were tilled).
"

	uri <- "doi:10.7910/DVN/NDL2T3"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "AfricaRice",
		publication = NA,
		project = "Sustainable Farming Program",
		carob_date = "2026-06-15",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Blessing Dzuda; Kora Simperegui",
		carob_completion = 98,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[basename(ff) == "data.xls" & basename(dirname(ff)) == "data"]
	r <- carobiner::read.excel(f)
	names(r) <- trimws(names(r))

	n_fert <- as.integer(r$`Number of inorganic fertilizer application`)
	dap1 <- r$`Days to first fertilizer application`
	dap2 <- r$`Days to second fertilizer application`
	OM_used <- tolower(r$`Organic input use`) == "yes"

	d <- data.frame(
		hhid = make.unique(r$barcode_household, sep="_"),
		interview_date = as.character(as.Date(r$`survey date`)),
		country = r$Country,
		region = r$Region,
		adm1 = r$State,
		latitude = r$Field_latitude,
		longitude = r$Field_longitude,
		geo_from_source = TRUE,
		geo_source = "GPS",
		field_size = r$`Field size (ha)`,
		age = as.numeric(r$`Farmer age`),
		sex = tolower(r$Gender),
		education = gsub("_", " ", r$`Farmer education`),
		land_tenure = c(own_land="owned", rent_in_land="rented", communal_land="communal", other="other")[r$`Land ownership`],
		season = ifelse(tolower(r$Season) == "wet season", "wet", "dry"),
		irrigated = r$`Production system` == "irrigated",
		crop = "rice",
		variety = c(FARO52="FARO 52", FARRO61="FARO 61", FARO59="FARO 59", GAWALR1="GAWAL R1")[r$`Variety used`],
		seed_source = gsub("_", " ", r$`Seed source`),
		seed_rate = as.numeric(r$`Quantity of seed used (kg/ha)`),
		land_prep_traction = c(manual="manual", animal="animal", mechanical="mechanical", "4wheel_tractor"="4 wheel tractor", "2wheel_tractor"="2 wheel tractor")[r$`Tillage method`],
		land_prep_times = as.integer(r$`Number of tillage`),
		land_leveled = tolower(r$`Land leveling`) == "yes",
		planting_method = gsub("line_seeding", "line sowing", r$`Crop establishement method`),
		planting_date = as.character(as.Date(r$`planting date`)),
		planting_timing = ifelse(r$`Planting at optimum sowing date` == "Yes", "optimal", "not optimal"),
		harvest_days = as.numeric(r$`Crop duration`),
		harvest_date = as.character(as.Date(r$`planting date`) + r$`Crop duration`),
		previous_crop_residue_management = gsub("_", " ", r$`Crop residue management`),
		OM_used = OM_used,
		OM_amount = ifelse(OM_used, r$`Quantity of organic input applied (kg/ha)`, NA),
		fertilizer_used = n_fert > 0,
		fertilizer_times = n_fert,
		fertilizer_dap = ifelse(n_fert == 0, NA, ifelse(n_fert == 1, dap1, paste(dap1, dap2, sep=";"))),
		N_fertilizer = r$`Quanity of N applied (kg/ha)`,
		weeding_done = r$`Number of weeding` > 0,
		weeding_times = as.integer(r$`Number of weeding`),
		herbicide_used = r$`Herbicide use` == "Yes",
		insecticide_used = r$`Insecticide use` == "Yes",
		insecticide_times = as.integer(r$`Number of insecticide application`),
		fungicide_used = r$`Number of disease control` > 0,
		fungicide_times = as.integer(r$`Number of disease control`),
		bird_control_times = as.integer(r$`Number of bird control`),
		# person-days per ha
		labour = r$`Labor input (person day/ha)`,
		yield = r$`Paddy yield (kg/ha)`,
		yield_part = "grain",
		yield_moisture = 14,
		on_farm = TRUE,
		is_survey = TRUE
	)
	d$trial_id <- d$hhid

	# P and K. The columns "P2O5" and "K2O" are products of the amount of fertilizer and an element fraction.
	# For NPK 15-15-15, P2O5 and K2O are equal, so that elemental K / P = 0.83 / 0.436 = 1.90.
	# That is the ratio of the columns K2O / P2O5 for 77 records in Kano (reported values are elemental P and K).
	# For 1192 records the ratio is 1 / 1.90, which no common fertilizer can have: the columns are switched.
	# With "P2O5" / 0.83 (or "K2O" / 0.436) / 0.15 * field size, the amount of NPK is a whole number of bags of 50 kg
	# for 88% of these records, and what remains of N is a whole number of bags of urea for 94%.
	# With the columns as labeled, the amount of NPK is a whole number of bags for only 5%.
	# Of the seven records with other ratios, the one in Kano matches the correct labels.
	Pcol <- r$`Quantity of P2O5 applied (kg/ha)`
	Kcol <- r$`Quantity of K2O applied (kg/ha)`
	switched <- r$State != "Kano" | (Kcol < 0.6 * Pcol)
	d$P_fertilizer <- ifelse(switched, Kcol, Pcol)
	d$K_fertilizer <- ifelse(switched, Pcol, Kcol)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
