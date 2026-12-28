# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Variations in rice grain zinc, iron and protein concentrations with genotypic, agronomic, soil and climatic variables: A meta-analysis

This database compiles a globally representative, meta-analysis–ready collection of rice biofortification experiments, capturing comprehensive plot-level information spanning environmental, genetic, agronomic, nutritional, and economic dimensions. It integrates detailed geographic and biophysical metadata (country, GPS coordinates, climate classification, aridity index, elevation, seasonal rainfall, long-term temperature and precipitation profiles), as well as full soil physicochemical characterization including pH, texture, organic carbon, macro- and micronutrient availability (N, P, K, Zn, Fe, etc.), cation exchange capacity, bulk density, and soil fertility status. For each trial entry, the dataset documents rice genetic background (species, subspecies, ecotype, cultivar name, variety type, origin, release year), crop establishment method, management practices (irrigation regime, tillage, residue recycling, farmyard manure use, inoculation), and full experimental treatment metadata — including nutrient application rates and forms (soil or foliar), growth-stage–specific timing, input economics, and treatment replication structures. The dataset further provides standardized agronomic outcomes such as total aboveground biomass, grain yield at 14% moisture, harvest index, nutrient-use efficiency (AEN, AEZn), and economic indicators (benefit–cost ratio). Critically, it includes high-resolution grain nutritional quality data, covering zinc, iron, protein, nitrogen, phytate, starch, oil, and a wide suite of mineral micronutrients (Ca, Mg, Se, B, Mn, Cu, Mo, Cd, As, Pb, Ni), along with associated uptake values and bioavailability-relevant molar ratios (e.g., phytate:Zn, phytate:Fe).
"

issues <- "
	Zhao et al. 2011 pools three countries (USA, Bangladesh, UK) without site split; country and coordinates left NA.
	950 rows lack trial coordinates and location (mostly Zhao et al. 2011 and unlocated studies).
	Suspected source unit/reporting errors kept as reported: Kandil et al. 2022 soil_N_total = 13000 mg/kg (1.3% N vs 0.94% SOC, likely 1.3 g/kg); Bashir et al. 2021 soil_K = 0.5 mg/kg (likely wrong unit); Dey et al. 2023 low grain_protein (0.75-4.4%) and derived grain_N (1.26 mg/g); Suman et al. 2021 ultra-low grain_Fe (0.033 and 0.067 mg/kg).
"

notes <- "
	Dropped two trailing blank/summary rows with missing study name in data.xls.
	Fixed source unit/decimal errors: soil_bd 1510 kg/m3 -> 1.51 g/cm3 (Baral 2023); available_k >10000 ug/kg -> mg/kg (Gogoi 2016, Jat 2011, Kumar 2022); test_weight_control 2625 -> 26.25 g (Elshayb 2022); recovered shifted grain_K (Shi 2020) and grain_Mn (Lei 2017) values stored in unit columns.
	Mapped soil_zn_mg_kg with zn_form == 'Total' (Hussain 2021; Li 2012 Fankou Pb-Zn mine at 4045 mg/kg) to soil_Zn_total and extractable Zn to soil_Zn.
	Converted Fakharzadeh et al. 2020 grain Cu uptake (kg/ha) to concentration (mg/g) using grain yield; set negative grain Cd/B readings (Joy 2017) to NA.
	Assigned country = Pakistan for Farooq et al. 2018 (Faisalabad and Sialkot) and re-geocoded misplaced/whole-degree sites from GeoNames (geo_from_source = FALSE).
	Missing: harvest_date and yield_moisture are not reported per study in the compilation.
	duplicate_of: 1255 records of Vandamme et al. 2016 are also in doi:10.7910/DVN/AMAZXA. 1200 have the same yield.
"

	uri <- "doi:10.7910/DVN/O71ROU"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "AfricaRice",
		publication = NA,
		related_to = "overlaps:doi_10.7910_DVN_AMAZXA",
		project = NA,
		design = NA,
		data_type = "compilation",
		treatment_vars = "variety;N_fertilizer;P_fertilizer;K_fertilizer;Zn_fertilizer;irrigated",
		response_vars = "yield;grain_Zn;grain_protein;grain_Fe", 
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-06-23",
		carob_completion = 100,	
		carob_effort = 6
	)
	

	f1 <- ff[basename(ff) == "data.xls"]

	# read as text to prevent column type guessing from corrupting numeric columns (e.g. value_grain_selenium)
	r1 <- carobiner::read.excel(f1, col_types = "text", na = c("NA", "?", "N/A", "na", "??", ""))
	# drop two trailing blank/summary rows without study name
	r1 <- r1[!is.na(r1$study), ]

	# clean mixed text/range/unit entries before numeric coercion
	elev <- gsub("700-4000", "2350", r1$elevation_masl)
	rain <- ifelse(r1$mean_annual_rainfall_mm == "1015-1115", "1065",
	        ifelse(r1$mean_annual_rainfall_mm == "1300-1500", "1400", r1$mean_annual_rainfall_mm))
	soil_ph <- ifelse(r1$soil_ph == "4.32 - 8.5", NA, r1$soil_ph)
	soc <- ifelse(r1$soc_pct == "5.6 g/ha", NA, r1$soc_pct)
	som <- ifelse(r1$som_pct == "21 g dm-3", NA, r1$som_pct)
	total_n <- ifelse(r1$total_n_pct %in% c("Low", "N"), NA, r1$total_n_pct)
	# soil P, K, exch K, S entries given in kg/ha or qualitative classes cannot be converted reliably without depth/BD -> NA
	soil_p <- ifelse(grepl("kg|Medium", r1$soil_available_p_mg_kg), NA, r1$soil_available_p_mg_kg)
	soil_k <- as.numeric(ifelse(grepl("kg|Medium", r1$available_k_mg_kg), NA, r1$available_k_mg_kg))
	# Gogoi 2016 (56250), Kumar 2022 (99107), Jat 2011 (123437.5) are in ug/kg (1000x mg/kg from kg/ha / 2.24 * 1000)
	soil_k[!is.na(soil_k) & soil_k > 10000] <- soil_k[!is.na(soil_k) & soil_k > 10000] / 1000
	soil_k_exch <- ifelse(grepl("kg|Ammonium", r1$exchangeable_k_mg_kg), NA, r1$exchangeable_k_mg_kg)
	# Baral et al. 2023 reports soil_bd in kg/m3 (1510 -> 1.51 g/cm3); "1.33 g/m3" is a unit typo for g/cm3
	soil_bd <- as.numeric(gsub(" g/m3", "", r1$soil_bulk_density_g_cm3))
	soil_bd[!is.na(soil_bd) & soil_bd > 100] <- soil_bd[!is.na(soil_bd) & soil_bd > 100] / 1000
	soil_zn <- as.numeric(gsub(" mg/ha", "", r1$soil_zn_mg_kg))
	soil_s <- as.numeric(ifelse(grepl("kg/ha", r1$soil_s_mg_kg), NA, r1$soil_s_mg_kg))
	# fertilizer rates: "No" -> 0; uncertain ("50?", "12.5?", "25?") or text labels -> NA
	p_rate <- as.numeric(ifelse(r1$p_application_rate_kg_ha %in% c("All", "50?"), NA, r1$p_application_rate_kg_ha))
	zn_rate <- as.numeric(ifelse(r1$zn_application_rate_soil_kg_ha %in% c("12.5?", "25?"), NA, r1$zn_application_rate_soil_kg_ha))
	fe_rate <- as.numeric(ifelse(r1$fe_application_rate_soil_kg_ha == "No", "0",
	           ifelse(r1$fe_application_rate_soil_kg_ha %in% c("Soil", "Fe Sulphate"), NA, r1$fe_application_rate_soil_kg_ha)))
	mn_rate <- as.numeric(ifelse(r1$mn_application_rate_soil_kg_ha == "No", "0", r1$mn_application_rate_soil_kg_ha))
	fym_rate <- as.numeric(ifelse(r1$fym_rate_kg_ha == "No", "0", r1$fym_rate_kg_ha))
	# Elshayb et al. 2022 has test_weight_control_g = 2625 (missing decimal point for 26.25 g)
	tw_crt <- as.numeric(r1$test_weight_control_g)
	tw_crt[!is.na(tw_crt) & tw_crt == 2625] <- 26.25
	# clean grain nutrient text artefacts, swapped unit/value columns (Lei 2017 Mn, Shi 2020 K), and negative BDL readings (Joy 2017)
	g_fe <- as.numeric(ifelse(grepl("[^0-9.eE+-]", r1$value_grain_fe), NA, r1$value_grain_fe))
	g_mn <- as.numeric(ifelse(!is.na(r1$value_grain_manganese) & r1$value_grain_manganese == "mg/kg", r1$unit_grain_manganese, r1$value_grain_manganese))
	g_k <- as.numeric(ifelse(is.na(r1$value_grain_k) & grepl("^[0-9.]+$", r1$unit_grain_k), r1$unit_grain_k, r1$value_grain_k))
	g_b <- as.numeric(ifelse(r1$value_grain_boron == "mg/kg", NA, r1$value_grain_boron))
	g_b[!is.na(g_b) & g_b < 0] <- NA
	g_cd <- as.numeric(r1$value_grain_cadmium)
	g_cd[!is.na(g_cd) & g_cd < 0] <- NA
	# Fakharzadeh et al. 2020 reports grain Cu uptake in kg/ha -> convert to concentration (mg/g = kg/ha / t/ha)
	gy_t <- as.numeric(r1$grain_yield_t_ha)
	g_cu_raw <- as.numeric(r1$value_grain_copper)
	g_cu <- ifelse(!is.na(r1$unit_grain_copper) & r1$unit_grain_copper == "kg/ha", g_cu_raw / gy_t, g_cu_raw / 1000)

	d1 <- data.frame(
		reference = r1$study,
		trial_id = paste(r1$code, r1$climate_zone, r1$study_type, sep = "-"),
		country = r1$country,
		location = r1$trialsite,
		latitude = as.numeric(r1$latitude),
		longitude = as.numeric(r1$longitude),
		elevation = as.numeric(elev),
		planting_date = ifelse(substr(r1$yr_experiment, 1, 4) %in% c("NA-Y", "Year"), NA, substr(r1$yr_experiment, 1, 4)),
		season = tolower(r1$season),
		rain = as.numeric(rain),
		temp = as.numeric(r1$mean_annual_temp_c),
		tmin = as.numeric(r1$mean_annual_min_temp_c),
		tmax = as.numeric(r1$mean_annual_max_temp_c),
		soil_type = r1$soiltype_reported,
		soil_depth = trimws(gsub("0-|cm$|0–|\u00a0", "", r1$soil_depth_cm_range)),
		soil_pH = ifelse(grepl("H2O|water|Buckman pH meter", r1$ph_method), as.numeric(soil_ph), NA),
		soil_pH_KCl = ifelse(grepl("KCl", r1$ph_method), as.numeric(soil_ph), NA),
		soil_pH_CaCl2 = ifelse(grepl("CaCl2", r1$ph_method), as.numeric(soil_ph), NA),
		soil_sand = as.numeric(r1$sand_pct),
		soil_clay = as.numeric(r1$clay_pct),
		soil_texture = gsub("clayey", "clay", tolower(r1$texture_recoded)),
		soil_SOC = as.numeric(soc),
		soil_SOM = as.numeric(som),
		soil_N_total = as.numeric(total_n) * 10000,
		soil_P = as.numeric(soil_p),
		p_method = r1$available_p_method,
		soil_K = soil_k,
		soil_K_exch = as.numeric(soil_k_exch) / 390,
		soil_CEC = as.numeric(r1$cec_cmolc_kg),
		soil_bd = soil_bd,
		soil_Zn = ifelse(!is.na(r1$zn_form) & r1$zn_form == "Total", NA_real_, soil_zn),
		soil_Zn_total = ifelse(!is.na(r1$zn_form) & r1$zn_form == "Total", soil_zn, NA_real_),
		soil_Cu = as.numeric(r1$soil_cu_mg_kg),
		soil_S = soil_s,
		soil_B = as.numeric(r1$soil_b_mg_kg),
		soil_Ca_exch = as.numeric(r1$soil_exchangeable_ca_mg_kg) / 200,
		soil_Mg_exch = as.numeric(r1$soil_exchangeable_mg_mg_kg) / 120,
		soil_Mn = as.numeric(r1$soil_mn_mg_kg),
		soil_Na_exch = as.numeric(r1$soil_exchangeable_na_mg_kg) / 230,
		irrigated = grepl("Irrigated", r1$production_environment),
		planting_method = tolower(r1$crop_establishment),
		variety = r1$rice_cultivar_name,
		variety_type = r1$variety_type,
		on_farm = as.logical(ifelse(!is.na(r1$experiment_type), grepl("On-farm", r1$experiment_type), NA)),
		treatment_trt = r1$treatment_description,
		treatment_crt = "control",
		rep = as.integer(as.numeric(r1$replications_n)),
		N_fertilizer_trt = as.numeric(r1$n_application_rate_kg_ha),
		N_fertilizer_crt = 0,
		P_fertilizer_trt = p_rate,
		P_fertilizer_crt = 0,
		K_fertilizer_trt = as.numeric(r1$k_application_rate_kg_ha),
		K_fertilizer_crt = 0,
		Zn_fertilizer_trt = zn_rate,
		Zn_fertilizer_crt = 0,
		Fe_fertilizer_trt = fe_rate,
		Fe_fertilizer_crt = 0,
		Mn_fertilizer_trt = mn_rate,
		Mn_fertilizer_crt = 0,
		residue_prevcrop_used = as.logical(ifelse(!is.na(r1$crop_residue_returned), grepl("yes", tolower(r1$crop_residue_returned)), NA)),
		OM_used = as.logical(ifelse(!is.na(r1$farmyard_manure_applied), grepl("yes", tolower(r1$farmyard_manure_applied)), NA)),
		OM_amount = fym_rate,
		OM_type = ifelse(grepl("yes", tolower(r1$farmyard_manure_applied)), "farmyard manure", "none"),
		land_prep_method = gsub("zero-tillage", "none", tolower(r1$tillage)),
		y_total_trt = as.numeric(r1$total_aboveground_biomass_t_ha) * 1000,
		y_total_crt = NA_real_,
		harvest_index_trt = as.numeric(r1$harvest_index),
		harvest_index_crt = as.numeric(r1$harvest_index_control),
		seed_weight_trt = as.numeric(r1$test_weight_1000_seed_g),
		seed_weight_crt = tw_crt,
		yield_trt = gy_t * 1000,
		yield_crt = as.numeric(r1$grain_yield_control_t_ha) * 1000,
		grain_Zn_trt = as.numeric(r1$value_grain_zn) / 1000,
		grain_Zn_crt = as.numeric(r1$grain_zn_control) / 1000,
		grain_fe_trt = g_fe / 1000,
		grain_fe_crt = as.numeric(r1$grain_fe_control) / 1000,
		# grain protein is already in %
		grain_protein_trt = as.numeric(r1$value_protein),
		grain_protein_crt = as.numeric(r1$protein_control),
		grain_P_trt = as.numeric(r1$value_grain_p) / 1000,
		grain_P_crt = NA_real_,
		grain_Cd_crt = as.numeric(r1$cadmium_control) / 1000,
		grain_Cd_trt = g_cd / 1000,
		grain_Mn_trt = g_mn / 1000,
		grain_Mn_crt = NA_real_,
		grain_Se_trt = as.numeric(r1$value_grain_selenium) / 1000,
		grain_Se_crt = NA_real_,
		grain_B_trt = g_b / 1000,
		grain_B_crt = NA_real_,
		grain_Cu_trt = g_cu,
		grain_Cu_crt = NA_real_,
		grain_K_trt = g_k / 1000,
		grain_K_crt = NA_real_,
		# grain N is in % -> convert to mg/g (* 10)
		grain_N_trt = as.numeric(r1$value_grain_n) * 10,
		grain_N_crt = NA_real_,
		grain_S_trt = as.numeric(r1$value_grain_sulphur) / 1000,
		grain_S_crt = NA_real_,
		is_survey = FALSE,
		crop = "rice",
		yield_part = "grain",
		geo_from_source = TRUE,
		yield_isfresh = NA
	)

	d <- reshape(d1, varying = list(c("y_total_trt", "y_total_crt"), c("harvest_index_trt", "harvest_index_crt"), c("seed_weight_trt", "seed_weight_crt"),
	                                c("yield_trt", "yield_crt"), c("grain_Zn_trt", "grain_Zn_crt"), c("grain_fe_trt", "grain_fe_crt"), c("grain_protein_trt", "grain_protein_crt"),
	                                c("grain_P_trt", "grain_P_crt"), c("grain_Cd_trt", "grain_Cd_crt"), c("grain_Mn_trt", "grain_Mn_crt"),c("grain_Se_trt", "grain_Se_crt"),
	                                c("grain_B_trt", "grain_B_crt"), c("grain_Cu_trt", "grain_Cu_crt"), c("grain_K_trt", "grain_K_crt"),
	                                c("grain_N_trt", "grain_N_crt"), c("grain_S_trt", "grain_S_crt"), c("treatment_trt", "treatment_crt"),
	                                c("N_fertilizer_trt", "N_fertilizer_crt"), c("P_fertilizer_trt", "P_fertilizer_crt"), c("K_fertilizer_trt", "K_fertilizer_crt"), 
	                                c("Zn_fertilizer_trt", "Zn_fertilizer_crt"), c("Fe_fertilizer_trt", "Fe_fertilizer_crt"), c("Mn_fertilizer_trt", "Mn_fertilizer_crt")),
	             v.names = c("y_total", "harvest_index", "seed_weight", "yield", "grain_Zn", "grain_Fe", "grain_protein", "grain_P", "grain_Cd", "grain_Mn", "grain_Se", "grain_B", "grain_Cu", "grain_K", "grain_N", "grain_S", "treatment", "N_fertilizer",
	                         "P_fertilizer", "K_fertilizer", "Zn_fertilizer", "Fe_fertilizer", "Mn_fertilizer"),
	             direction = "long")
	
	d$time <- d$id <- NULL
	### Fixing country names
	P <- carobiner::fix_name(d$country)
	P <- gsub("Côte d’Ivoire", "Côte d'Ivoire", P)
	P <- gsub("Lao PDR", "Laos", P)
	P <- gsub("Phillipines", "Philippines", P)
	P <- gsub("The Philippines", "Philippines", P)
	P <- gsub("USA, Bangladesh, UK", NA, P)
	P <- gsub("USA", "United States", P)
	d$country <- P
	# Farooq et al. 2018 sites (Faisalabad and Sialkot) are in Pakistan
	d$country[is.na(d$country) & d$reference == "Farooq et al. 2018"] <- "Pakistan"
	
	### 
	d$season <- ifelse(grepl("wet|cool|boro", d$season), "wet", 
	            ifelse(grepl("dry|hot|post-rainy", d$season), "dry", d$season))
	
	d$season <- gsub("winter \\(rabi\\)|rabi\\?", "rabi", d$season)
	
	d$soil_texture <- gsub("loamy", "loam", d$soil_texture)
	d$soil_texture <- gsub("sandy", "sand", d$soil_texture)
	d$soil_texture <- gsub("na", NA, d$soil_texture)
	
	### Fixing planting method 
	
	P <- carobiner::fix_name(d$planting_method)
	P <- gsub("^direct seeded$|direct-seed|direct seeded rice|direct sowing|^sowing$", "direct seeding", P)
	P <- gsub("aerobic unpuddled\\?", "unknown", P)
	P <- gsub("dibbled", "dibbling", P)
	P <- gsub("drill sowing", "drilling", P)
	P <- gsub("drilled sowing", "drilling", P)
	P <- gsub("puddled-transplanted", "transplanting", P)
	P <- gsub("seed drilling", "drilling", P)
	P <- gsub("tpr, dsr, ar", "transplanting; direct seeding", P)
	P <- gsub("^transplanted$", "transplanting", P)
	d$planting_method <- P
	d$soil_depth <- as.numeric(d$soil_depth)
	
	
	### Fixing lon and lat error 
	
	geo <- data.frame(
	  country= c("Bangladesh","Bangladesh", "Pakistan", "Pakistan", "Cameroon", "Cameroon", "Iran", rep("India",2), rep("Malawi", 11)),
	  location = c("Chandbill", "Hatikata", "Sheikhupura", "University of Agriculture, Faisalabad", "Wakwa","Yagoua", "Mazandaran province", "Eastern Himalaya","University of Calcutta", "Bandawe Tembo village", "Bereu", "Bridge to Kasuwa", "Chembelwa village", "Chizongwe", "Kasongo", "Mapelela", "Nkhapa village", "Puertete village", "Sani village", "Chilambe village"),
	  lon = c(88.6678, 88.831, 73.998, 73.075, 13.626, 15.236, 51.919, 91.732, 88.362, 34.149, 34.849, 33.985, 34.843, 34.324, 34.2636, 34.916, 34.294, NA, 34.302, 35.4333),
	  lat = c(23.748, 23.662, 31.7141, 31.429, 7.170, 10.347, 36.332,26.123, 22.575, -11.874, -16.148, -11.422, -14.023, -13.160, -12.872, -16.1015, -11.608, NA, -13.020, -15.2833),
	  geo_from = FALSE
	)
	
	
	d <- merge(d, geo, by= c("country", "location"), all.x = TRUE)
	d$longitude[!is.na(d$lon)] <- d$lon[!is.na(d$lon)]
	d$latitude[!is.na(d$lat)] <- d$lat[!is.na(d$lat)]
	d$geo_from_source[!is.na(d$geo_from)] <- d$geo_from[!is.na(d$geo_from)]
	d$lon <- d$lat <- d$geo_from <-  NULL
	
	i <- grepl("Dakahlia Governorate", d$location) & grepl("Egypt", d$country)
	d$longitude[i] <- 31.573
	d$latitude[i] <- 31.179
	d$geo_from_source[i] <- FALSE
	
	i <- grepl("Puducherry Research farm", d$location) & grepl("India", d$country)
	d$longitude[i] <- 79.834
	d$latitude[i] <- 11.953
	d$geo_from_source[i] <- FALSE
	
	i <- grepl("Ankazomiriotra, ANK2", d$location) & grepl("Madagascar", d$country)
	d$longitude[i] <- 46.516
	d$latitude[i] <- -19.663
	d$geo_from_source[i] <- FALSE
	
	i <- grepl("Jerlun, Kangkong", d$location) & grepl("Malaysia", d$country)
	d$longitude[i] <- 100.264
	d$latitude[i] <- 6.2707
	d$geo_from_source[i] <- FALSE
	
	i <- grepl("Doho rice irrigation scheme", d$location) & grepl("Uganda", d$country)
	d$longitude[i] <- 30.122
	d$latitude[i] <- 0.264
	d$geo_from_source[i] <- FALSE
	
	i <- grepl("King Faisal University", d$location) & grepl("Saudi Arabia", d$country)
	d$longitude[i] <- 49.599
	d$latitude[i] <- 25.3407
	d$geo_from_source[i] <- FALSE
	
	i <- grepl("CMU", d$location) & grepl("Thailand", d$country)
	d$longitude[i] <- 98.954
	d$latitude[i] <- 18.808
	d$geo_from_source[i] <- FALSE
	
	d$planting_date[which(d$planting_date>2026)] <- NA
	
	# Fix whole-degree / misplaced coordinates - sourced from GeoNames
	# Coimbatore -> https://www.geonames.org/1273865
	# Amol (RRI Iran, lat 36.0) -> https://www.geonames.org/143534
	# Idete, Kilombero (lat -9..-4 sequence) -> https://www.geonames.org/159516
	# Khunti (was in Uttarakhand; Jharkhand centroid) -> https://www.geonames.org/1266622
	# Lohardaga (Jharkhand centroid) -> https://www.geonames.org/1264839
	# Meerut (had Aligarh coords) -> https://www.geonames.org/1263214
	# SKUAST Jammu (34.35 = Kashmir) -> https://www.geonames.org/1269321
	# IGKV Raipur (was in Maharashtra) -> https://www.geonames.org/1258980
	# NARC Islamabad (33.4, 73.8) -> https://www.geonames.org/1176615
	# Miryang (lat 36.6) -> https://www.geonames.org/1841149
	# Doho rice scheme (was in Kasese) -> https://www.geonames.org/11433663
	# Sakha ARS (lat/lon swapped); Sakha -> https://www.geonames.org/349808
	
	geo_fix <- data.frame(
		pattern = c("Tamil Nadu Agricultural University", "Pantnagar", "Pantnagar", "Pantnagar",
					"Amol Township", "Faisalabad", "Idete", "Banaras Hindu University",
					"BHU Agriculture Research farm", "New Delhi", "Khunti", "Khunthi",
					"Lohardaga", "Ranchi", "Meerut", "Sher-e-Kashmir", "Raipur", "Pusa",
					"D-block", "Islamabad", "Mingora", "IRRI", "COTARROZ", "Miryang", "Doho",
					"Chiang Mai", "Sakha", "Sakha", "Dakawa", "Rice Research Institute",
					"Gazipur", "Bario", "kalalan", "Bekenu", "Batu Niah", "Sebauh", "Sibuti",
					"Seterus"),
		lat_old = c(11, 29, 29, 29.0158, 36, 31, NA, 25.3, 25.18, 28.9667, 29.92, 23.69,
					23.69, 23.69, 27.9326, 34.3488, 20.2333, 25.9833, 22.65, 33.4, 34.6,
					13.954, 39.02, 36.6, 0.264, 18.7833, 30.9533, 31.1167, -7.4262, 23.859,
					23.85, 4.755, 4.755, 4.755, 4.755, 4.755, 4.755, 4.755),
		lon_old = c(77, 79.29, 79.05, 79.3, 52.05, 73, NA, 88.05, 80.3, 77.1667, 78.57, 85.27,
					85.27, 85.27, 78.1008, 74.4, 79.2667, 84.6667, 88.9, 73.8, 73.2167,
					121.339, -9.03, 128.75, 30.122, 98.0833, 31.1219, 31.0667, 37.7004, 90.824,
					90.82, 115, 115, 115, 115, 115, 115, 115),
		lat_new = c(11.0056, 29.022, 29.022, 29.022, 36.4697, 31.429, -8.1, 25.2643, 25.2643,
					28.6333, 23.0761, 23.0761, 23.4331, 23.34, 28.98, 32.7353, 21.2333, 25.98,
					22.9686, 33.7215, 34.7801, 14.1699, 39.0394, 35.4933, 0.9244, 18.7833,
					31.1219, 31.0889, -6.4348, 23.9908, 23.9908, 3.7406, 3.9861, 4.0539, 3.8,
					3.1167, 4.0414, NA),
		lon_new = c(76.9661, 79.4932, 79.4932, 79.4932, 52.3508, 73.075, 36.4833, 82.9938,
					82.9938, 77.1667, 85.2781, 85.2781, 84.68, 85.31, 77.7064, 74.8617, 81.6333,
					85.68, 88.4924, 73.0433, 72.3293, 121.244, -8.7397, 128.7489, 34.0072, 98.95,
					30.9533, 30.9472, 37.5387, 90.4018, 90.4018, 115.4639, 115.525, 113.8441,
					113.75, 113.2667, 113.8119, NA)
	)
	
	for (j in seq_len(nrow(geo_fix))) {
		f <- geo_fix[j, ]
		# rows in d whose location contains the pattern...
		m <- grepl(f$pattern, d$location, fixed = TRUE)
		# ...and that still have the old (wrong) coordinates
		if (!is.na(f$lat_old)) {
			m <- m & abs(d$latitude - f$lat_old) < 1e-3 & abs(d$longitude - f$lon_old) < 1e-3
		}
		m[is.na(m)] <- FALSE
		# replace with corrected coordinates
		d$latitude[m]  <- f$lat_new
		d$longitude[m] <- f$lon_new
		d$geo_from_source[m] <- FALSE
		if (sum(m) == 0) message("no match: ", f$pattern, " ", f$lat_old, ", ", f$lon_old)
	}
	
	d <- unique(d)

	d$record_id <- seq_len(nrow(d))
	pm <- trimws(d$p_method)
	pm[!nzchar(pm)] <- NA_character_
	dlong <- data.frame(
		record_id = d$record_id,
		soil_P = d$soil_P,
		method = pm
	)
	dlong <- dlong[!is.na(dlong$soil_P), ]
	d$soil_P <- d$p_method <- NULL

	# the plots of Vandamme et al. are also in their own dataset, that does not have the plots with Fe; found by country and yield
	d$duplicate_of <- ifelse((d$reference %in% "Vandamme et al. 2016") & is.na(d$Fe_fertilizer), "doi_10.7910_DVN_AMAZXA", NA)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}

