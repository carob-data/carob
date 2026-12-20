# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_CH4: daily soil methane flux (g CH4-C / ha / day).
# sampling_position: chamber/soil sampling position within plot ("R" = row, "Int" = inter-row).

carob_script <- function(path) {

"
N2O and CH4 dataset from a long-term cassava-based conservation agriculture experiment in Cambodia

These are the raw data of the paper 'Impacts of long-term cassava-based conservation agriculture systems on soil greenhouse gas emissions in Cambodia' authored by Vira Leng, Laurent Thuriès, Vang Seng, Florent Tivet, Phearum Mark, Chhay Ngin, Try Yorn, Titouan Filloux, Pascal Lienhard, Johan Six, Lyda Hok, Stéphane Boulakia, Manuel Reyes, P. V. Vara Prasad, Rémi Cardinael.

More specifically, the data comprise nitrous oxide (N2O) and methane (CH4) emissions from 2 years of field measurement at the long-term experimental site at Bos Khnor Research station in Cambodia, comparing conventional cassava-based cropping systems to different no-till systems (including or not cover crops and rotation with maize). It also includes weather data, as well as measured driving variables of GHG emissions, such as water-filled pore space (WFPS) and soil mineral nitrogen at 0-20 and 20-40 cm.
"

notes <- "
	Plot-season table d holds the 24 annual plot-season records (2022/23 and 2023/24 from Crop Pro. & Cum GHG emissions, excluding 2022/24 two-year summary rows).
	Multi-date, 2-depth soil mineral N (0-20 and 20-40 cm) and daily GHG fluxes (soil_N2O, soil_CH4) are stored in long format (dlong) linked by record_id, date, depth_top/depth_bottom, and sampling_position.
	Small negative colorimetric lab-blank values in soil_NO3, soil_NH4, and soil_N (down to -1.08 mg/kg) are clamped to 0.
	Global Radiation (MAX W/m2) in Climate data is mapped to irad rather than srad.
	Crop Pro. & Cum GHG emissions has no yield column; Yield_scaled_CH4_kg_ha was not inverted to yield.
	Not processed: Sheet 'Cover crops before Mz 2022-24' (cover crop biomass, C, and N inputs before maize), P_fertilizer, K_fertilizer, irrigated.
"

	uri <- "doi:10.18167/DVN1/66Z6JP"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIRAD;MAFFKH;ETH;RUA;KSU",
		publication = "doi:10.1016/j.agee.2026.110363",
		project = NA,
		carob_effort = NA,
		carob_date = "2026-04-21",
		design = NA,
		data_type = "experiment",
		treatment_vars = "land_prep_method;N_fertilizer;intercrops;crop_rotation",
		response_vars = "soil_N2O;soil_CH4",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "251207_Leng et al., dataset for GHG emissions paper 2022-2024. revised.xlsx"]

	r2 <- carobiner::read.excel(f1, sheet = "Soil data 2022-24 at 0-20 cm")
	r3 <- carobiner::read.excel(f1, sheet = "Soil data 2022-24 at 20-40 cm")
	r4 <- carobiner::read.excel(f1, sheet = "GHG emissions 2022-24")
	r5 <- carobiner::read.excel(f1, sheet = "Crop Pro. & Cum GHG emissions")
	r7 <- carobiner::read.excel(f1, sheet = "Climate data_Jan 22 - Apr 24")

	# Keep only the 24 annual plot-season rows (exclude 2022/24 two-year summary rows)
	r5a <- r5[r5$Cropping_season %in% c("2022/23", "2023/24"), ]

	d <- data.frame(
		record_id = seq_len(nrow(r5a)),
		planting_date = substr(r5a$Cropping_season, 1, 4),
		crop = tolower(r5a$Main_crop),
		treatment = r5a$`Treatment ID`,
		rep = as.integer(r5a$Replicate),
		N_fertilizer = r5a$Cum_N_input_kg_ha_yr,
		land_prep_method = ifelse(grepl("CTM", r5a$`Treatment ID`), "conventional", "none"),
		crop_rotation = ifelse(grepl("NTR1-Cs|NTR2-Cs", r5a$`Treatment ID`), "cassava;maize",
			ifelse(grepl("NTR1-Mz|NTR2-Mz", r5a$`Treatment ID`), "maize;cassava", "none")),
		intercrops = ifelse(grepl("NTR1-Mz|NTR2-Mz", r5a$`Treatment ID`), "millet;sunn hemp;cowpea",
			ifelse(grepl("NTR1-Cs", r5a$`Treatment ID`), "millet;sunn hemp", "none")),
		location = "Bos Khnor Research station",
		country = "Cambodia",
		longitude = 105.3180,
		latitude = 12.18248,
		trial_id = ifelse(substr(r5a$Cropping_season, 1, 4) == "2022", "1", "2"),
		on_farm = FALSE,
		is_survey = FALSE,
		yield_part = ifelse(grepl("Maize", r5a$Main_crop), "grain", "roots"),
		geo_from_source = FALSE
	)

	# Long table 1: Soil mineral N at 0-20 cm and 20-40 cm
	s1 <- data.frame(
		planting_date = substr(r2$Cropping_season, 1, 4),
		crop = tolower(r2$Main_crop),
		treatment = r2$Treatment_ID,
		rep = as.integer(r2$Replicate),
		date = as.character(as.Date(r2$Sampling_date)),
		sampling_position = r2$Sampling_position,
		depth_top = 0,
		depth_bottom = 20,
		soil_NO3 = pmax(r2$NO3_N_mg_kg_soil, 0),
		soil_NH4 = pmax(r2$NH4_N_mg_kg_soil, 0),
		soil_N = pmax(r2$Soil_minN_mg_kg_soil, 0)
	)
	s2 <- data.frame(
		planting_date = substr(r3$Cropping_season, 1, 4),
		crop = tolower(r3$Main_crop),
		treatment = r3$Treatment_ID,
		rep = as.integer(r3$Replicate),
		date = as.character(as.Date(r3$Sampling_date)),
		sampling_position = r3$Sampling_position,
		depth_top = 20,
		depth_bottom = 40,
		soil_NO3 = pmax(r3$`NO3_N_mg_kg_ soil`, 0),
		soil_NH4 = pmax(r3$NH4_N_mg_kg_soil, 0),
		soil_N = pmax(r3$Soil_minN_mg_kg_soil, 0)
	)
	dsoil <- carobiner::bindr(s1, s2)

	# Long table 2: Daily GHG fluxes
	dghg <- data.frame(
		planting_date = substr(r4$Cropping_season, 1, 4),
		crop = tolower(r4$Main_crop),
		treatment = r4$Treatment_ID,
		rep = as.integer(r4$Replicate),
		date = as.character(as.Date(r4$Sampling_date)),
		sampling_position = r4$Chambers_position,
		soil_N2O = r4$g_N2O_N_day_ha,
		soil_CH4 = r4$g_CH4_C_day_ha
	)

	key_cols <- c("planting_date", "crop", "treatment", "rep")
	dsoil <- merge(d[, c("record_id", key_cols)], dsoil, by = key_cols, all.y = TRUE, sort = FALSE)
	dghg <- merge(d[, c("record_id", key_cols)], dghg, by = key_cols, all.y = TRUE, sort = FALSE)
	dlong <- carobiner::bindr(
		dsoil[, c("record_id", "date", "sampling_position", "depth_top", "depth_bottom", "soil_NO3", "soil_NH4", "soil_N")],
		dghg[, c("record_id", "date", "sampling_position", "soil_N2O", "soil_CH4")]
	)
	dlong <- dlong[!is.na(dlong$record_id), ]

	#### weather data
	dw <- data.frame(
		date = as.character(as.Date(r7$Date)),
		temp = r7$`Temperature (AVG °C)`,
		tmin = r7$`Temperature (MIN °C)`,
		tmax = r7$`Temperature (MAX °C)`,
		prec = r7$`Precipitation (SUM mm)`,
		irad = r7$`Global Radiation (MAX W/m²)`,
		rhum = r7$`Relative Humidity (AVG % RH)`,
		rhmn = r7$`Relative Humidity (MIN % RH)`,
		rhmx = r7$`Relative Humidity (MAX % RH)`,
		wspd = r7$`Wind Speed (AVG km/h)` / 3.6, # km/h -> m/s
		wspdmx = r7$`Wind Speed (MAX km/h)` / 3.6,
		location = "Bos Khnor Research station",
		country = "Cambodia",
		longitude = 105.3180,
		latitude = 12.18248,
		geo_from_source = FALSE
	)

	carobiner::write_files(path, meta, d, long = dlong, wth = dw, notes=notes)
}


