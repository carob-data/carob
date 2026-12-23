# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Rice yield gaps and nitrogen-use efficiency in the Northwestern Indo-Gangetic Plains of India: Evidence based insights from heterogeneous farmers’ practices

A large database of individual farmer field data (n = 4,107) for rice production in the Northwestern Indo- Gangetic Plains of India was used to decompose rice yield gaps and to investigate the scope to reduce nitrogen (N) inputs without compromising yields. Stochastic frontier analysis was used to disentangle efficiency and resource yield gaps, whereas data on rice yield potential in the region were retrieved from the Global Yield Gap Atlas to estimate the technology yield gap. Rice yield gaps were small (ca. 2.7 t ha-1, or 20% of potential yield, Yp) and mostly attributed to the technology yield gap (ca. 1.8 t ha-1, or ca. 15% of Yp). Efficiency and resource yield gaps were negligible (less than 5% of Yp in most districts). Small yield gaps were associated with high input use, particularly irrigation water and N, for which small yield responses were observed. N partial factor productivity (PFP-N) was 45-50 kg grain kg-1 N for fields with efficient N management and approximately 20% lower for the fields with inefficient N management. Improving PFP-N appears to be best achieved through better matching of N rates to the variety types cultivated and by adjusting the amount of urea applied in the 3rd split in correspondance with the amount of diammonium-phosphate applied earlier in the season. Future studies should assess the potential to reduce irrigation water without compromising rice yield and to broaden the assessment presented here to other indicators and at the cropping systems level.
"

notes <- "
	Measured crop-cut grain yield (GY_kgpha) is used for yield when available, falling back to farmer-reported self_kgpha.
	Nutrient rates use the pre-computed per-ha columns: total_nitrogen_i (kg N/ha), tot_p / 2.29 (P2O5 to elemental P), and tot_k / 1.2051 (K2O to elemental K).
	Land areas in Acre (0.404686 ha), Decimal (0.004047 ha), and Kattha (0.0338 ha) are converted to ha (cropland, cropland_used, field_size).
	Fungicide spelling 'pramiconazole' mapped to propiconazole; one duplicate uniqueID disambiguated via make.unique().
	Not processed: herbi_amount, insect_amount, final_fungi_perha (formulated product doses in mL or g per acre/ha without ai concentration); Sheet1 (3-row lookup note).
"

	uri <- "hdl:11529/10548774"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICAR;IARI;CIMMYT;CSSRI;BISA",
		publication = NA,
		project = NA,
		carob_date = "2026-05-15",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "Rice yield gaps and nitrogen-use efficiency in the Northwestern.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet = "kk9 - Copy", na = c("", "NA"), col_types = "text")

	# Helper for numeric columns read as text (only known non-numeric tokens -> NA)
	to_num <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "NA", "na", "N/A", ".")] <- NA_character_
		as.numeric(x)
	}

	# Convert land area units to hectares
	u_land <- trimws(r1$Main_Group.consent_yes.land_units.unit)
	u_fac <- ifelse(grepl("Acre", u_land), 0.404686,
		ifelse(grepl("Decimal", u_land), 0.00404686,
		ifelse(grepl("Kattha", u_land), 0.0338, NA_real_)))

	# Parse Excel serial dates (>40000) cleanly; smaller values (e.g. 136) are day-of-year and left NA
	p_raw <- to_num(r1$Main_Group.consent_yes.bg5.date_tpr)
	p_date <- ifelse(!is.na(p_raw) & p_raw > 40000, as.character(as.Date(p_raw, origin = "1899-12-30")), NA_character_)
	h_raw <- to_num(r1$Main_Group.consent_yes.date_harvest)
	h_date <- ifelse(!is.na(h_raw) & h_raw > 40000, as.character(as.Date(h_raw, origin = "1899-12-30")), NA_character_)

	gy <- to_num(r1$GY_kgpha)
	sy <- to_num(r1$self_kgpha)

	hhid_raw <- paste(r1$data_collector, r1$uniqueID, sep = "-")
	hhid_uniq <- make.unique(hhid_raw, sep = "_")

	d <- data.frame(
		hhid = hhid_uniq,
		trial_id = hhid_uniq,
		latitude = to_num(r1$Latitude),
		longitude = to_num(r1$Longitude),
		country = trimws(r1$Main_Group.consent_yes.bg1.name_coun),
		adm1 = trimws(r1$state),
		adm2 = trimws(ifelse(grepl("Others", r1$Main_Group.consent_yes.bg1.location_select.block),
			r1$Main_Group.consent_yes.bg1.location_select.block_oth,
			r1$Main_Group.consent_yes.bg1.location_select.block)),
		location = trimws(r1$Main_Group.consent_yes.bg1.location_select.village),
		season = trimws(r1$Main_Group.consent_yes.bg1.farmer_info.name_crop),
		survey_year = as.integer(to_num(r1$Main_Group.consent_yes.bg1.farmer_info.name_year)),
		yield_moisture = to_num(r1$Main_Group.consent_yes.bg2.quad_1.grain_moist1),
		yield = ifelse(!is.na(gy), gy, sy),
		age = to_num(r1$Main_Group.consent_yes.bg3.hh_age),
		education = trimws(r1$Main_Group.consent_yes.bg3.hh_edu),
		farmland_owned = to_num(r1$Main_Group.consent_yes.land_units.land_owned) * u_fac,
		cropland = to_num(r1$Main_Group.consent_yes.land_units.total_land) * u_fac,
		cropland_used = to_num(r1$Main_Group.consent_yes.land_units.total_culitland) * u_fac,
		field_size = to_num(r1$Main_Group.consent_yes.land_units.total_riceArea) * u_fac,
		crop_cut = grepl("Yes", r1$Main_Group.consent_yes.cropcut_info, ignore.case = TRUE),
		soil_type = trimws(r1$Main_Group.consent_yes.land_info_1.soil_type),
		previous_crop = tolower(trimws(r1$Main_Group.consent_yes.land_info_1.crop_beforeRice)),
		variety = trimws(r1$name_variety),
		variety_type = tolower(trimws(r1$Main_Group.consent_yes.bg5.type_variety)),
		planting_method = trimws(r1$Main_Group.consent_yes.bg5.crop_estab),
		planting_date = p_date,
		seed_rate = to_num(r1$total_seed) * 2.47105,
		seed_source = trimws(ifelse(grepl("Others", r1$Main_Group.consent_yes.bg5.seed_source),
			r1$Main_Group.consent_yes.bg5.seed_source_oth,
			r1$Main_Group.consent_yes.bg5.seed_source)),
		land_prep_method = trimws(r1$Main_Group.consent_yes.bg5.tillage_type),
		harvest_date = h_date,
		harvest_days = to_num(r1$Main_Group.consent_yes.harvest_days_tpr),
		OM_used = grepl("Yes", r1$Main_Group.consent_yes.manure_group.manure, ignore.case = TRUE),
		OM_type = ifelse(!is.na(r1$Main_Group.consent_yes.manure_group.type_manure), "farmyard manure", "none"),
		OM_amount = to_num(r1$Main_Group.consent_yes.manure_group.total_fym),
		fertilizer_used = grepl("yes", r1$Main_Group.consent_yes.inorganic_applied, ignore.case = TRUE),
		fertilizer_type = trimws(r1$Main_Group.consent_yes.fert_group.inorganic_name),
		N_fertilizer = to_num(r1$total_nitrogen_i),
		P_fertilizer = to_num(r1$tot_p) / 2.29,
		K_fertilizer = to_num(r1$tot_k) / 1.2051,
		fertilizer_amount = to_num(r1$total_fertilizer_perha),
		Zn_fertilizer = to_num(r1$total_Zinc),
		S_fertilizer = to_num(r1$total_SSP) * 0.12 * 2.47105,
		irrigated = grepl("Yes", r1$Main_Group.consent_yes.bg8.irrigation, ignore.case = TRUE),
		irrigation_source = trimws(r1$Main_Group.consent_yes.bg8.irrgation_grp.irri_source),
		weeding_method = gsub("not any", "none", tolower(trimws(r1$weed_conMethod))),
		weeding_done = !grepl("not any", tolower(trimws(r1$weed_conMethod))),
		insecticide_used = grepl("yes", r1$Main_Group.consent_yes.bg9.insect_used, ignore.case = TRUE),
		insecticide_times = as.integer(to_num(r1$insecticide_times)),
		insecticide_product = tolower(trimws(r1$insect_name)),
		insecticide_cost = to_num(r1$insecticide_costperha),
		fungicide_used = grepl("yes", r1$Main_Group.consent_yes.bg9.fungi_used, ignore.case = TRUE),
		fungicide_times = as.integer(to_num(r1$fungicide_times)),
		fungicide_product = tolower(trimws(r1$fungi_name)),
		herbicide_times = as.integer(to_num(r1$herbicide_times)),
		herbicide_product = trimws(r1$herbicide_name),
		herbicide_cost = to_num(r1$herbicideprice_perha),
		soil_bd = to_num(r1$bd),
		soil_SOC = to_num(r1$soc),
		soil_texture = tolower(trimws(r1$Texture)),
		soil_pH = to_num(r1$Ph),
		tmin = to_num(r1$min_temp),
		tmax = to_num(r1$max_temp),
		temp = to_num(r1$mean_temp),
		srad = to_num(r1$srad),
		crop = "rice",
		currency = "INR",
		on_farm = TRUE,
		is_survey = TRUE,
		yield_part = "grain",
		geo_from_source = TRUE
	)
	d$herbicide_used <- !is.na(d$herbicide_times) & d$herbicide_times > 0

	# Standardize fertilizer_type
	P <- carobiner::fix_name(d$fertilizer_type)
	P <- gsub(" ", ";", P)
	P <- gsub("dap", "DAP", P)
	P <- gsub("mop", "KCl", P)
	P <- gsub("others|zinc", "unknown", P)
	P <- gsub("npk", "NPK", P)
	P <- gsub("ssp", "SSP", P)
	P <- gsub("tsp", "TSP", P)
	d$fertilizer_type <- P

	# Standardize land_prep_method
	P <- carobiner::fix_name(d$land_prep_method)
	P <- gsub(" ", ";", P)
	P <- gsub("4_wh_tractor_rotavator|2_wh_tractor_rotavator", "rotovating", P)
	P <- gsub("disc_harrow", "harrowing", P)
	P <- gsub("puddler_wet_tillage", "puddled", P)
	P <- gsub("tyne_cultivator|dsr_machine", "mechanical puddling", P)
	P <- gsub("dsr_hand_broadcasted", "manual puddling", P)
	P <- gsub("strip_tillage", "strip tillage", P)
	P <- gsub("no_tillage", "none", P)
	P <- gsub("others", "unknown", P)
	d$land_prep_method <- P

	# Standardize planting_method
	d$planting_method <- ifelse(grepl("transplanted", d$planting_method, ignore.case = TRUE), "transplanting",
		gsub("broadcasted", "broadcasting", gsub("DSR ", "", d$planting_method)))

	# Standardize irrigation_source
	d$irrigation_source <- carobiner::replace_values(d$irrigation_source,
		c("Canal", "Groundwater", "Groundwater Others", "Groundwater River", "Others", "Pond Groundwater", "River Groundwater"),
		c("canal", "groundwater", "groundwater; unknown", "groundwater; river", "unknown", "pond; groundwater", "river; groundwater"),
		must_have = FALSE
	)

	# Standardize previous_crop and season
	d$previous_crop <- carobiner::replace_values(d$previous_crop,
		c("tamato", "vegitable", "bajra", "50", "green manuring"),
		c("tomato", "vegetable", "pearl millet", "unknown", "unknown"),
		must_have = FALSE
	)
	d$season <- carobiner::replace_values(d$season,
		c("Boro/ Rabi", "Kharif/ Aman"),
		c("rabi", "kharif"),
		must_have = FALSE
	)

	# Standardize herbicide, insecticide, and fungicide active ingredients
	d$herbicide_product <- carobiner::replace_values(d$herbicide_product,
		c("AVTAAR CRYSTAL", "BASF VALOR-32", "Pendimethalin", "Butachlore", "Glyphosate",
		  "Nominee gold", "others", "Pretilachlore", "Rifit plus", "Sathi-Pyrazosulfuron Ethyl", "Thiobencarb"),
		c("clodinafop", "pendimethalin", "pendimethalin", "butachlor", "glyphosate",
		  "bispyribac-sodium", "unknown", "pretilachlor", "pretilachlor", "pyrazosulfuron", "thiobencarb"),
		must_have = FALSE
	)

	d$insecticide_product <- carobiner::replace_values(d$insecticide_product,
		c("actara-thiamethoxam", "admire-imidacloprid 70 wg", "ampligo", "bifenthrin 10% ec",
		  "buprofezin 25% sc", "capcadis-thiamethoxam 75% sg", "cartap hydrochloride", "chess-pymetrozine",
		  "chloropyriphos", "chloropyriphos+cypermethrin", "coragen", "daman gold",
		  "fame-flubendiamide", "fertera", "force 15-tefluthrin", "furadan",
		  "glamour-imidacloprid+ethiprole", "imidachloprid", "lambda cyhalothrin", "mortar",
		  "others", "pexaloan-triflumezopyrim", "slayer-thiamethoxam", "token-dinotefuran 20% sg",
		  "vibrant-thiocyclam hydrogen oxalate", "virtako-thiamethoxam 1% + chlorantraniliprole 0.5% gr"),
		c("thiamethoxam", "imidacloprid", "chlorantraniliprole", "bifenthrin",
		  "buprofezin", "thiamethoxam", "cartab", "pymetrozine",
		  "chlorpyrifos", "chlorpyrifos; cypermethrin", "chlorantraniliprole", "beauveria bassiana hf 23",
		  "flubendiamide", "chlorantraniliprole", "tefluthrin", "carbofuran",
		  "imidacloprid; ethiprole", "imidacloprid", "lambda-cyhalothrin", "cartab",
		  "unknown", "triflumezopyrim", "thiamethoxam", "dinotefuran",
		  "thiocyclam", "thiamethoxam; chlorantraniliprole"),
		must_have = FALSE
	)

	d$fungicide_product <- carobiner::replace_values(d$fungicide_product,
		c("amistar top-azoxystrobin+difenoconazole", "bavistin", "bhim-tricyclazole 75% w/w",
		  "blue copper-copper oxychloride 50wp", "cryzol-hexaconazole 5%sc",
		  "custodia-azoxystrobin 11% + tebuconazole 18.3%", "folicur-tebuconazole",
		  "galileo-picoxystrobin 7% + propiconazole 12% sc", "nativo-tebuconazole+trifloxystrobin",
		  "others", "pramiconazole", "pulsor-thiflizamide-24%sc",
		  "saaf-carbendazim12%+mancozeb 63%wp", "sheathmar-validamycin", "ultra"),
		c("azoxystrobin; difenoconazole", "carbendazim", "tricyclazole",
		  "copper oxychloride", "hexaconazole",
		  "azoxystrobin; tebuconazole", "tebuconazole",
		  "picoxystrobin; propiconazole", "tebuconazole; trifloxystrobin",
		  "unknown", "propiconazole", "thifluzamide",
		  "carbendazim; mancozeb", "validamycin", "mancozeb"),
		must_have = FALSE
	)

	d$soil_texture <- gsub("fine\\(moderate\\)", "fine", d$soil_texture)
	d <- d[!is.na(d$field_size) & d$field_size > 0, ]

	carobiner::write_files(path, meta, d, notes = notes)
}
