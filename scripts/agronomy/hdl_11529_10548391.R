# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_density_class   farmer-practice plant density category ("<50, 000", "< 55, 000", "> 55, 000" plants/ha)
# soil_depth_class      categorical soil depth range ("<50 cm", ">50 cm")

carob_script <- function(path) {

"
Tanzania Performance Trials 2016

2017-18 Performance Trials in Tanzania by TAMASA
"

issues <- "
	Actual N, P, K fertilizer rates are missing for 50 of 108 Nutrient Expert plots (Northern regions and 8 Iringa farms) and for soil test (ST) and state recommendation (SR) plots.
	Nine plot yields are missing (including all four treatments on farms 6 and 105); farm 25 control yield (19813 kg/ha) is a likely data entry error, kept as reported.
	K_soil_value is labeled cmol/kg in the variable list but values (7.8-1599) indicate mg/kg; stored as soil_K in mg/kg.
"

notes <- "
	Extracted all four populated treatments (control, nutrient expert, soil test, state recommendation) from 108 on-farm maize trials in Tanzania (2017-18).
	Set planting_date = '2017' and harvest_date = '2018' from Season/Date ('2017_18'); Field size (0.0025-0.01 ha) stored as plot_area (m2).
	NE recommended density (53,000 plants/ha) mapped to plant_density on nutrient expert rows; categorical FP_PD and Soil_depth kept as plant_density_class and soil_depth_class.
	Georeferenced villages via Google Maps and missing/unlocated villages via GADM 4.1 adm3 ward centroids (geo_from_source = FALSE); fixed Songwe/Mbozi Magamba and Mpanda coordinates.
	Missing: yield_moisture (yields reported at standard moisture content, so yield_isfresh = TRUE).
	NOT PROCESSED
	Data(source)-* sheets (Omonada, Kersa, Bako, Gobusayo, Jimma, NOT Area 2, IFA_NOT): leftover Ethiopian TAMASA template sheets unrelated to this Tanzania dataset.
	Variable list & description: codebook only, no observations.
"

	uri <- "hdl:11529/10548391"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield",
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-09-24",
		carob_completion = 90,
		carob_effort = 7
	)

	f <- ff[basename(ff) == "TAMASA_NE_PT_Data_Tanzania_2017_18(Blurred).xlsx"]
	r <- carobiner::read.excel(f, sheet="Data (NE database) ")

	res_mgmt <- trimws(tolower(as.character(r$Residue_tc)))
	res_mgmt[res_mgmt == "7.4999999999999997e-2"] <- "0.075"

	base <- data.frame(
		trial_id = as.character(r$Data_no.),
		country = r$Country,
		adm1 = r$Region,
		adm2 = r$District,
		adm3 = r$Ward,
		location = r$Village,
		crop = tolower(r$Crop),
		variety_type = tolower(r$`Variety type`),
		# Field size is 0.0025-0.01 ha (25-100 m2) -> plot_area in m2
		plot_area = as.numeric(r$`Field size`) * 10000,
		plant_density_class = trimws(as.character(r$FP_PD)),
		soil_depth_class = trimws(as.character(r$Soil_depth)),
		residue_prevcrop_used = res_mgmt != "removed all",
		previous_crop_residue_management = res_mgmt,
		soil_P = as.numeric(r$P_soil_value),
		# Variable list says cmol/kg but values (7.8-1599) are mg/kg
		soil_K = as.numeric(r$K_soil_value),
		planting_date = "2017",
		harvest_date = "2018",
		yield_part = "grain",
		yield_isfresh = TRUE,
		on_farm = TRUE,
		is_survey = FALSE,
		irrigated = r$Water != "fully rainfed",
		geo_from_source = FALSE
	)

	ctrl <- data.frame(
		treatment = "control",
		yield = as.numeric(r$GY_control),
		N_fertilizer = 0,
		P_fertilizer = 0,
		K_fertilizer = 0,
		plant_density = NA_real_
	)

	ne <- data.frame(
		treatment = "nutrient expert",
		yield = as.numeric(r$NE_Y_actual),
		N_fertilizer = as.numeric(r$NE_N_actual),
		P_fertilizer = as.numeric(r$NE_P2O5_actual) / 2.29,
		K_fertilizer = as.numeric(r$NE_K2O_actual) / 1.2051,
		plant_density = as.numeric(r$NE_PD)
	)

	st <- data.frame(
		treatment = "soil test",
		yield = as.numeric(r$GY_ST),
		N_fertilizer = NA_real_,
		P_fertilizer = NA_real_,
		K_fertilizer = NA_real_,
		plant_density = NA_real_
	)

	sr <- data.frame(
		treatment = "state recommendation",
		yield = as.numeric(r$GY_SR),
		N_fertilizer = NA_real_,
		P_fertilizer = NA_real_,
		K_fertilizer = NA_real_,
		plant_density = NA_real_
	)

	d <- cbind(rbind(base, base, base, base), rbind(ctrl, ne, st, sr))

	# Village-level Google Maps coordinates (Mpanda is in Nyimbili ward, Mbozi/Songwe, not Katavi)
	geo <- data.frame(
		location = c(
			"Ntuchi - Kanondo", "Kitosi", "Mvimwa - Mission", "Maporomoko", "Mlombo", "Nyimbili", "Hasamba", "Mpanda", "Hantesya", "Kiruru Ibweijewa", "Mbambua", "Rau river",
			"Ghona", "Ngasinyi", "Kyomu", "Ngaritati", "Koboko", "Kikatiti", "Ngurdoto", "Kikwe", "Lendikinya", "Gyekrum-Arusha", "Qurus", "Gongali", "Tlawi", "Masqaroda",
			"Harsha", "Silaloda", "Mangisa", "Dareda Kati", "Nakwa", "Riroda", "Measkron", "Endasiwold", "Bassotughang", "Ndaleta", "Mwitikira"
		),
		latitude = c(
			-7.714, -7.748, -7.809, -9.308, -8.403, -9.205, -9.146, -9.205, -9.213, -3.714, -3.759, -3.394,
			-3.455, -3.239, -3.476, -3.267, -3.192, -3.4, -3.327, -3.425, -3.339, -3.351, -3.392, -3.392, -3.916, -3.895,
			-3.995, -3.836, -4.001, -4.213, -4.247, -4.299, -4.453, -4.407, -4.343, -5.231, -6.584
		),
		longitude = c(
			31.152, 31.157, 31.122, 32.774, 32.009, 33.056, 33.006, 33.056, 32.985, 37.588, 37.603, 37.372,
			37.529, 37.358, 37.512, 37.044, 37.077, 36.946, 36.913, 36.832, 36.362, 35.671, 35.652, 35.652, 35.482, 35.37,
			35.342, 35.443, 35.37, 35.553, 35.702, 35.644, 35.492, 35.499, 35.312, 36.499, 35.661
		),
		geo_uncertainty = NA_real_,
		geo_source = "Google Maps"
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	# GADM 4.1 adm3 ward centroids for unlocated or missing villages (Magamba is in Mbozi, Songwe)
	no_coords <- is.na(d$latitude) | is.na(d$longitude)
	geo_adm3 <- data.frame(
		adm3 = c("Maboga", "Ulanda", "Irole", "Uhambingeto", "Bumilayinga", "Igombavanu", "Ikweha", "Msangeni", "Shighatini", "Isuto", "Iyunga Mapinduzi", "Santilya", "Uwemba", "Makoga", "Ulembwe", "Laela", "Mgombasi", "Rwinga", "Kilagano", "Maposeni", "Mtunduru", "Magamba", "Siha Kati"),
		longitude = c(35.3159, 35.5286, 35.9024, 35.9739, 35.0826, 35.1137, 34.9102, 37.626, 37.6252, 33.2568, 33.3825, 33.3923, 34.7912, 34.5651, 34.6364, 31.9902, 36.0826, 36.2022, 35.2825, 35.4496, 34.4987, 32.9134, 37.0856),
		latitude = c(-7.9289, -7.819, -7.7725, -7.5688, -8.3955, -8.2315, -8.3269, -3.6166, -3.6667, -9.0753, -9.073, -9.1373, -9.4737, -9.334, -9.3502, -8.6096, -10.0367, -10.471, -10.4174, -10.4874, -4.8578, -8.621, -3.1887),
		geo_uncertainty = c(18441, 13891, 19683, 12957, 10467, 12765, 20473, 6779, 5535, 10868, 5990, 7536, 12589, 10832, 11787, 15617, 37083, 16201, 22605, 18046, 15815, 10943, 2585),
		geo_source = "GADM 4.1, adm3"
	)
	i <- match(d$adm3, geo_adm3$adm3)
	use <- no_coords & !is.na(i)
	d$longitude[use] <- geo_adm3$longitude[i[use]]
	d$latitude[use] <- geo_adm3$latitude[i[use]]
	d$geo_uncertainty[use] <- geo_adm3$geo_uncertainty[i[use]]
	d$geo_source[use] <- geo_adm3$geo_source[i[use]]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
