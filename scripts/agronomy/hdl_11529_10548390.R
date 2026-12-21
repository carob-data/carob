# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Ethiopia Performance Trials 2016

Performance trials (N=52) in two zones (West Shewa and Jimma) in Ethiopia. Trials comprise four nutrient management treatments, namely control with zero fertilizer; and three fertilizer recommendations to achieve the same target yield based on regional fertilizer recommendation, a Nutrient Expert (IPNI software) based recommendation and a soil-test NE based recommendation.  Trials were conducted on-farm with four plots per farm. Observations include biomass and grain yields, as well as pre-sowing pH, nitrogen and phosphorus levels. Some N & K data are missing.
"

issues <- "
	For the 28 West Shewa (Bako) farms, yields in TAMASA_NE_PT_Data_Ethiopia_2016 (Blurred).xlsx are ~3-5% lower than in TAMASA_ET_PT_2016F.xlsx Revised Data; Revised Data (explicitly adjusted to 12.5% moisture) is used.
	Coordinates from the Blurred NE database are rounded to 0.1 degree (~11 km) for farmer privacy, causing shared coordinates across nearby villages.
"

notes <- "
	TAMASA_ET_PT_2016F.xlsx Revised Data (52 farms x 4 treatments = 208 plots) merged 1-to-1 by farm with Soil and fertilizer data (N-P2O5-K2O converted to elemental N, P, K) and complementary soil/management/blurred-coordinate metadata from TAMASA_NE_PT_Data_Ethiopia_2016 (Blurred).xlsx Data (NE database).
	Total biomass weight, stand count, and cob count measured on 18 m2 harvest area (4 m x 4.5 m; gross plot 100 m2) converted to per-ha (x10000/18); grain yield is already adjusted to 12.5% moisture.
	Residue_tc fractions x100 to % and Removed all mapped to 0%.
	MISSING: exact planting and harvest dates, irrigation status, and variety names.
	NOT PROCESSED
	TAMASA_ET_PT_2016F.xlsx: Raw Data (superseded by Revised Data), Grain MC(%) (harvest moisture; yield is already adjusted to 12.5%), Summary.
	TAMASA_NE_PT_Data_Ethiopia_2016 (Blurred).xlsx: Data(source)-* sheets (missing fertilizer rates) and 6 NE database rows with no yield observations.
"

	uri <- "hdl:11529/10548390"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		carob_effort = NA,
		carob_date = "2026-06-08",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "TAMASA_ET_PT_2016F.xlsx"]
	f2 <- ff[basename(ff) == "TAMASA_NE_PT_Data_Ethiopia_2016 (Blurred).xlsx"]

	r3 <- carobiner::read.excel(f1, sheet="Revised Data", na=".")
	r4 <- carobiner::read.excel(f1, sheet="Soil and fertilizer data", fix_names=TRUE, na=".")
	r6 <- carobiner::read.excel(f2, sheet="Data (NE database) ")

	# 52 farms x 4 treatments in exact 4-row blocks; fill farm-level columns downward within each block
	farm_id <- rep(seq_len(nrow(r4)), each=4)
	first_row <- seq(1, nrow(r3), by=4)

	d1 <- data.frame(
		farm_id = farm_id,
		country = "Ethiopia",
		adm1 = carobiner::fix_name(r3$Region, "title"),
		adm2 = carobiner::fix_name(r3$Zone, "title"),
		adm3 = carobiner::fix_name(r3$Districts, "title"),
		location = carobiner::fix_name(r3$Location, "title"),
		elevation = as.numeric(r3$Altitude[first_row])[farm_id],
		treatment = r3$Treatments,
		crop = "maize",
		planting_date = "2016",
		# Harvested net plot area is 18 m2 (4 m x 4.5 m); gross plot size is 100 m2 (10 m x 10 m)
		plot_area = 100,
		plant_density = as.numeric(r3$`Crop Stand count`) / 18 * 10000,
		cob_density = as.numeric(r3$`No of cobs`) / 18 * 10000,
		fwy_total = as.numeric(r3$`Total Biomass Weight (kg)`) / 18 * 10000,
		yield = as.numeric(r3$`Kernel yield       (kg/ha)`),
		yield_moisture = 12.5,
		yield_part = "grain",
		soil_pH = as.numeric(r3$pH[first_row])[farm_id],
		soil_N_total = as.numeric(r3$`TN               (%)`[first_row])[farm_id] * 10000, # % to mg/kg
		soil_P = as.numeric(r3$`Av. P (ppm)`[first_row])[farm_id],
		on_farm = TRUE,
		is_survey = FALSE
	)

	# Reshape 52-row farm fertilizer sheet 1-to-1 by farm_id and treatment
	r4$farm_id <- seq_len(nrow(r4))
	r4_long <- reshape(r4,
		varying = c("Control", "NE.Recomm", "Regional.Recom", "Soil.Test.Based.Recom"),
		v.names = "NPK",
		timevar = "treatment",
		times = c("Control", "NE Recommendation", "Regional Recommendation", "Soil Test Based Recommendation"),
		idvar = "farm_id",
		direction = "long"
	)
	rownames(r4_long) <- NULL
	npk <- do.call(rbind, strsplit(r4_long$NPK, split="-"))
	d_fert <- data.frame(
		farm_id = r4_long$farm_id,
		treatment = r4_long$treatment,
		N_fertilizer = as.numeric(npk[, 1]),
		P_fertilizer = as.numeric(npk[, 2]) / 2.29, # P2O5 to P
		K_fertilizer = as.numeric(npk[, 3]) / 1.2051 # K2O to K
	)
	d <- merge(d1, d_fert, by=c("farm_id", "treatment"), all.x=TRUE)

	# Link complementary farm metadata (blurred coords, Bako soil pH/P, texture, residue, tillage) from r6
	# r6 has 52 farms with non-NA yield matching r3's 52 farms (1-24 Jimma by exact yields; 25-52 Bako in order)
	r6_ok <- r6[!is.na(r6$GY_ST), ]
	r3_ctrl <- d1$yield[d1$treatment == "Control"] / 1000
	r3_st <- d1$yield[d1$treatment == "Soil Test Based Recommendation"] / 1000
	r6_map <- integer(nrow(r4))
	for (k in 1:24) {
		diff_y <- abs(r6_ok$GY_control[1:24] - r3_ctrl[k]) + abs(r6_ok$GY_ST[1:24] - r3_st[k])
		r6_map[k] <- which.min(diff_y)
	}
	r6_map[25:52] <- 25:52
	r6_matched <- r6_ok[r6_map, ]

	res_raw <- r6_matched$Residue_tc
	res_perc <- ifelse(res_raw == "Removed all", 0, as.numeric(ifelse(res_raw == "Removed all", NA, res_raw)) * 100)
	d_meta <- data.frame(
		farm_id = seq_len(nrow(r4)),
		variety_type = tolower(r6_matched$`Variety type`),
		land_prep_method = tolower(r6_matched$Tillage),
		previous_crop_residue_perc = res_perc,
		previous_crop_residue_management = ifelse(res_raw == "Removed all", "removed", "retained"),
		soil_texture = carobiner::replace_values(r6_matched$soil_texture, c("Clayey", "Cleyey", "Loamy"), c("clay", "clay", "loam")),
		soil_color = tolower(r6_matched$soil_color),
		soil_pH_ne = as.numeric(r6_matched$Soil_pH),
		soil_P_ne = as.numeric(r6_matched$P_soil_value),
		longitude = as.numeric(r6_matched$Longitude),
		latitude = as.numeric(r6_matched$Latitude),
		geo_from_source = TRUE,
		geo_uncertainty = 10000
	)
	d <- merge(d, d_meta, by="farm_id", all.x=TRUE)
	# Fill missing Bako soil pH and P from NE database
	d$soil_pH[is.na(d$soil_pH)] <- d$soil_pH_ne[is.na(d$soil_pH)]
	d$soil_P[is.na(d$soil_P)] <- d$soil_P_ne[is.na(d$soil_P)]
	d$soil_pH_ne <- d$soil_P_ne <- NULL

	# Harmonize admin names
	d$adm1[d$adm1 == "Oromiya"] <- "Oromia"
	d$adm2[d$adm2 == "West Showa"] <- "West Shewa"
	d$trial_id <- paste0("PT2016_", sprintf("%02d", d$farm_id))
	d$farm_id <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
