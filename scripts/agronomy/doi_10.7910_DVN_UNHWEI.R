# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
The dataset includes agronomic and climatic records collected from 2015 to 2025, as well as soil data collected in 2015, 2023, and 2026. Data were collected at the AfricaRice research station in M'Bé, Bouaké, Côte d'Ivoire (7.8528° N, 5.1111° W), from a long-term experiment (LTE) established on upland rice-based cropping systems. The experiment was conducted in large plots, with an elementary plot size of 152 m². The LTE comprises a range of cropping systems differing in: • Soil tillage: conventional tillage (disc ploughing followed by harrowing) or no-till conservation agriculture; • Crop association and rotation: continuous rice cultivation or rice-maize rotations; • Cover crops: annual or perennial legume species; • Cropping season: sowing in March, June, or July; • Upland rice variety: NERICA 4 or WAB 56-50; • Fertilization: no fertilizer application or NPK fertilization; • Seed treatment: with or without fungicide and insecticide treatment. Agronomic data were obtained through field observations and measurements conducted within the LTE plots.
"

issues <- "
	2025 F0+ and F1+ P-S-Ca rates are described in synthesis metadata, but Crop_Cover_Crop_Fertilization contains only F0 and F1.
	Cover crop and unharvested rotation phases have NA yield (kept for rotation and management history).
"

notes <- "
	Used Crop_Cover_Crop_Fertilization (actual plot-year fertilization) rather than System_Fertilization.
	Dropped 116 phantom 2025 treated subplot rows where Treated_Plot_Size_m2 = 0 and yield = NA (no seed treatment applied).
	Fixed Plot_ID typo in 6 Soil 2015-1.xls (B3P6C6 in System 5 corrected from C14 to G14); split 7 Soil 2023-26-1.xls into 2023 and 2026 rows.
	Missing: yield_moisture (unreported for plot yields).
	Not processed: 7 Soil 2023-26-1.xls uncropped reference plots I1-I3 (forest) and J1-J3 (tall-grass fallow); Nbpods_m_2 (planting hills/poquets per m2); quadrat yields/sub-samples; 8 Water infiltration 2023-1.xls; 9 Meteorological data 2015-25.xls.
"

	uri <- "doi:10.7910/DVN/UNHWEI"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "AfricaRice; CIRAD",
		publication = NA,
		project = "Sustainable and Diversified Rice-based Farming Systems",
		data_type = "experiment",
		treatment_vars = "land_prep_method;crop_rotation;seed_treatment;variety;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield",
		carob_completion = 100,
		carob_contributor = "Kora Simperegui",
		carob_effort = 12,
		carob_date = "2026-08-26",
		design = NA
	)

	f1 <- ff[basename(ff) == "5 Agronomy 2015-2025-1.xls"]
	f2 <- ff[basename(ff) == "6 Soil  2015-1.xls"]
	f3 <- ff[basename(ff) == "7 Soil 2023-26-1.xls"]

	# Read f1 as text to avoid warning on unused column BC1322 ("2 43") and preserve mixed dates
	na_vals <- c("n/a", "no data", "NA", "nA", "NM", "CNE", "")
	r1 <- carobiner::read.excel(f1, na=na_vals, col_types="text")
	r2 <- carobiner::read.excel(f2, na=na_vals)
	r3 <- carobiner::read.excel(f3, na=na_vals)

	# Parse mixed ISO, D/M/YYYY, and Excel serial dates
	convert_mixed_date <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("-", "")] <- NA
		is_iso <- !is.na(x) & grepl("^\\d{4}-\\d{2}-\\d{2}", x)
		x[is_iso] <- substr(x[is_iso], 1, 10)
		x[is_iso & x < "1950-01-01"] <- NA_character_
		is_date <- !is.na(x) & grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", x)
		x[is_date] <- format(as.Date(x[is_date], format = "%d/%m/%Y"), "%Y-%m-%d")
		is_num <- !is_iso & !is_date & !is.na(x) & grepl("^\\d+(\\.\\d+)?$", x)
		nums <- as.numeric(x[is_num])
		x[is_num] <- ifelse(nums >= 18264, format(as.Date(nums, origin = "1899-12-30"), "%Y-%m-%d"), NA_character_)
		x[!is_iso & !is_date & !is_num] <- NA_character_
		x
	}

	d <- data.frame(
		country = "Côte d'Ivoire",
		location = "M'be",
		plot_id = r1$Plot_ID,
		rep = as.integer(r1$Replicate),
		trial_id = as.character(r1$Year),
		latitude = 7.8528,
		longitude = -5.1111,
		geo_from_source = TRUE,
		crop = gsub("\\(|\\)", "", tolower(r1$Main_Crop)),
		intercrops = gsub("\\(|\\)", "", tolower(r1$Crop_Association)),
		intercrop_type = "unknown",
		variety = r1$Main_Crop_Variety,
		planting_date = r1$Main_Crop_Sowing,
		emergence_date = r1$Emergence,
		flowering_date = r1$Flowering,
		maturity_date = r1$Maturity,
		harvest_date = r1$Harvesting,
		weeding_dates = r1$Weeding,
		weeding_done = !is.na(r1$Weeding),
		plant_height = as.numeric(r1$Average_Plant_Height_cm),
		plot_area_treated = as.numeric(r1$Treated_Plot_Size_m2),
		plot_area_non_treated = as.numeric(r1$Untreated_Plot_Size_m2),
		yield_treated = as.numeric(r1$`Treated_Plot_Yield_kg_ ha_1`),
		yield_non_treated = as.numeric(r1$`Untreated_Plot_Yield_kg_ ha_1`),
		grain_fill = (1 - as.numeric(r1$`%_Empty_Grains`)) * 100, # proportion -> %
		crop_rotation = r1$Cropping_System_Rotation,
		previous_crop_burnt = as.integer(r1$Burning) == 1L,
		land_prep_method = ifelse(is.na(r1$Soil_Tillage), "none", "conventional"),
		# Actual plot-year fertilization: F0 is no fertilizer; F1 is N-P-K 104-21-30
		N_fertilizer = ifelse(r1$Crop_Cover_Crop_Fertilization == "F0", 0, 104),
		P_fertilizer = ifelse(r1$Crop_Cover_Crop_Fertilization == "F0", 0, 21),
		K_fertilizer = ifelse(r1$Crop_Cover_Crop_Fertilization == "F0", 0, 30),
		S_fertilizer = 0,
		Ca_fertilizer = 0,
		irrigated = FALSE
	)

	# Standardize crop rotation string ("+" -> "_" intercrop, "/" or "//" -> ";" sequence)
	rot <- tolower(d$crop_rotation)
	rot <- gsub("\\s*\\([^)]*\\)", "", rot)
	rot <- gsub(" sc", "", rot)
	rot <- gsub(" with tillage and straw burning", "", rot)
	rot <- gsub(" with tillage and straw retention", "", rot)
	rot <- gsub("\\s*//\\s*", ";", rot)
	rot <- gsub("\\s*/\\s*", ";", rot)
	rot <- gsub("\\s*\\+\\s*", "_", rot)
	rot <- gsub("stylo", "stylosanthes", rot)
	d$crop_rotation <- trimws(rot)

	# Standardize crop and intercrops
	d$intercrops <- gsub("\\s*\\+\\s*", "_", d$intercrops)
	d$intercrops <- ifelse(grepl("_", d$intercrops), trimws(sub("^[^_]*_", "", d$intercrops)), "")
	d$intercrops[d$intercrops == "v. radiata"] <- "mung bean"
	d$intercrops <- gsub("stylo", "stylosanthes", d$intercrops)
	d$intercrops[d$intercrops == ""] <- NA
	d$intercropped <- !is.na(d$intercrops)
	d$intercrop_type[!d$intercropped] <- "none"

	d$crop[d$crop == "stylo"] <- "stylosanthes"

	d$fertilizer_used <- !(d$K_fertilizer == 0 & d$N_fertilizer == 0 & d$P_fertilizer == 0)
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$yield_isfresh <- TRUE
	d$yield_part <- "grain"
	d$yield_part[d$crop == "cassava"] <- "roots"
	d$yield_part[d$crop %in% c("pigeon pea", "dolichos")] <- "seed"
	d$yield_part[d$crop == "stylosanthes"] <- "aboveground biomass"

	# Fix raw-data date typos before parsing
	d$maturity_date[d$maturity_date == "3/11/20017"] <- "3/11/2017"
	d$harvest_date[tolower(d$harvest_date) == "no harvest"] <- NA
	d$planting_date[d$planting_date %in% c("Not sown (ants and bees)", "17")] <- NA
	d$flowering_date[d$flowering_date == "16/092018"] <- "16/09/2018"

	date_vars <- c("emergence_date", "flowering_date", "maturity_date", "weeding_dates", "planting_date", "harvest_date")
	d[date_vars] <- lapply(d[date_vars], convert_mixed_date)

	# Reshape treated vs untreated subplots into long seed_treatment factor
	d$row_id <- seq_len(nrow(d))
	d <- reshape(d,
		varying = list(c("yield_treated", "yield_non_treated"), c("plot_area_treated", "plot_area_non_treated")),
		v.names = c("yield", "plot_area"),
		timevar = "seed_treatment",
		times = c("treated", "untreated"),
		idvar = "row_id",
		direction = "long"
	)
	rownames(d) <- NULL
	d$row_id <- NULL

	# Drop phantom 2025 treated subplot rows where Treated_Plot_Size_m2 = 0 and yield = NA
	d <- d[!(d$seed_treatment == "treated" & !is.na(d$plot_area) & d$plot_area == 0 & is.na(d$yield)), ]

	# 2015 soil profile data (fix Plot_ID typo: B3P6C6 in System 5 is G14, not C14)
	pid2 <- r2$Plot_ID
	pid2[r2$`Plot_ID_Sup_ID_2015-2016` == "B3P6C6"] <- "G14"

	s_2015 <- data.frame(
		date = "2015",
		plot_id = pid2,
		depth_top = as.numeric(carobiner::replace_values(r2$Horizon, c("0-5 cm", "15-25 cm", "35-45 cm"), c(0, 15, 35))),
		depth_bottom = as.numeric(carobiner::replace_values(r2$Horizon, c("0-5 cm", "15-25 cm", "35-45 cm"), c(5, 25, 45))),
		soil_pH = r2$pH_H2O,
		soil_EC = r2$EC25_µs_cm_1 / 1000, # uS/cm -> mS/cm
		soil_SOC = r2$Organic_C_gkg_1_2015 / 10, # g/kg -> %
		soil_clay = r2$`Clay_%`,
		soil_silt = r2$`Silt_%`,
		soil_sand = r2$`Sand_%`,
		soil_bd = r2$Bulk_Density_g_cm_3
	)

	# Exclude uncropped Forest (I1-I3) and Fallow (J1-J3) reference plots not present in agronomic table d
	r3c <- r3[r3$Plot_ID %in% d$plot_id, ]
	dtop3 <- as.numeric(carobiner::replace_values(r3c$Horizon, c("0 -5cm", "05-10 cm", "10 -20 cm", "20 -30 cm", "30 -50 cm"), c(0, 5, 10, 20, 30)))
	dbot3 <- as.numeric(carobiner::replace_values(r3c$Horizon, c("0 -5cm", "05-10 cm", "10 -20 cm", "20 -30 cm", "30 -50 cm"), c(5, 10, 20, 30, 50)))

	s_2023 <- data.frame(
		date = "2023",
		plot_id = r3c$Plot_ID,
		depth_top = dtop3,
		depth_bottom = dbot3,
		soil_pH = r3c$pH_H2O,
		soil_SOC = r3c$Organic_C_gkg_1_2023 / 10, # g/kg -> %
		soil_clay = r3c$`Clay_%`,
		soil_silt = r3c$`Silt_%`,
		soil_sand = r3c$`Sand_%`,
		soil_bd = r3c$Bulk_Density_g_cm_3,
		soil_FC = r3c$pF2_Volum_Water_content_cm3_cm_3,
		# Total element concentrations by XRF (% -> mg/kg)
		soil_Mn_total = r3c$`Mn_%` * 10000,
		soil_Mg_total = r3c$`Mg_%` * 10000,
		soil_Mo_total = r3c$`Mo_%` * 10000,
		soil_Fe_total = r3c$`Fe_%` * 10000,
		soil_Cd_total = r3c$`Cd_%` * 10000,
		soil_Pb_total = r3c$`Pb_%` * 10000,
		soil_Cr_total = r3c$`Cr_%` * 10000,
		soil_Co_total = r3c$`Co _%` * 10000,
		soil_K_total = r3c$`K_%` * 10000,
		soil_Ni_total = r3c$`Ni_%` * 10000,
		soil_Cu_total = r3c$`Cu_%` * 10000,
		soil_Zn_total = r3c$`Zn_%` * 10000,
		soil_As_total = r3c$`As_%` * 10000,
		soil_S_total = r3c$`S_%` * 10000,
		soil_P_total = r3c$`P_%` * 10000,
		soil_Al_total = r3c$`Al_%` * 10000,
		soil_Ca_total = r3c$`Ca_%` * 10000,
		soil_Ti_total = r3c$`Ti_%` * 10000,
		soil_Se_total = r3c$`Se_%` * 10000,
		soil_Na_total = r3c$`Na_%` * 10000
	)

	s_2026 <- data.frame(
		date = "2026",
		plot_id = r3c$Plot_ID,
		depth_top = dtop3,
		depth_bottom = dbot3,
		soil_SOC = r3c$Organic_C_gkg_1_2026 / 10, # g/kg -> %
		soil_N_total = r3c$N_gkg_1_2026 * 1000 # g/kg -> mg/kg
	)

	soil <- carobiner::bindr(s_2015, s_2023, s_2026)

	carobiner::write_files(path, meta, d, long=soil, issues=issues, notes=notes)
}
