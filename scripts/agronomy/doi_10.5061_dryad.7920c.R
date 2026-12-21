# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Reducing soil disturbance may limit erosion, but many still consider tillage essential for seedbed preparation, particularly on poorly drained soils. Our objective was to quantify tillage and fertilizer management effects after 45 yr {21 in continuous corn [Zea mays L.] [CC] and 24 in corn–soybean [Glycine max (L.) Merr.] [CS] rotation} on a somewhat poorly drained silt loam near Belleville, IL. Four tillage (moldboard plow [MP], chisel tillage [ChT], alternate tillage [AT], and no-till [NT]) and five fertilizer (no fertilization, N-only, N+NPK starter, NPK+NPK starter, and NPK broadcast) treatments were evaluated. With N, P, and K fertilizer, yields were similar for tilled and NT treatments, averaging 8.73 Mg ha–1 for CC and 11.93 Mg ha–1 and 3.70 Mg ha–1 for rotated corn and soybean. Below recommended soil-test values resulted in NT yielding less than tilled treatments even though soil test P, K, and pH were similar. No-till with N, P, and K increased soil organic matter (OM) to 27.6 g kg–1 (20.5 g kg–1 in all other treatments), with the greatest increase from 0- to 5-cm. No-till treatments showed stratification of P and K, but it had no effect on yield. No excessive pH stratification was observed. Overall, fertilizer management predominantly influenced crop yield and with complete NPK management non-tilled yields were similar to tilled, even on flat, somewhat-poorly drained soils. No-till with NPK management therefore may allow farmers to maintain high yields while reducing soil and nutrient losses."

notes <- "
	Leaf micronutrient concentrations (B, Fe, Cu, Mn, Zn, Al, Na) converted from ppm (mg/kg) to mg/g (/1000).
	soil_SOM is kept directly in % (OM_percent); TEC (meq/100g) is mapped to soil_CEC rather than soil_EC.
	soil_P uses Mehlich-3 P (2013) where available and Bray-1 P (1978-2011) otherwise, stored in long with method (Mehlich3 vs Bray1).
	Fixed exact matching on Fert_st so NPKplusNPKst is no longer masked by grepl('NPK', ...).
	Not processed: BRC_TxF_soils_increments_1990_2013.csv (multi-depth soil stratification), Lodging_pct, irrigated.
"

	uri <- "doi:10.5061/dryad.7920c"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=NA,
		data_organization = "SIU;BOU",
		publication = "doi:10.2134/agronj2015.0397",
		project = NA,
		data_type = "experiment",
		treatment_vars = "land_prep_method;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_effort = NA,
		carob_date = "2025-06-06"
	)

	f1 <- ff[basename(ff) == "BRC_TxF_Plant_tissue_1990_2014 Corn.csv"]
	f2 <- ff[basename(ff) == "BRC_TxF_soils_composite_78 83 90 99 2011 2013.csv"]
	f3 <- ff[basename(ff) == "BRC_TxF_yield_1970-2015.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)

	##### Process plant tissue
	d1 <- data.frame(
		plot_id = as.character(r1$Plot.Idnum),
		date = r1$Year,
		rep = r1$Rep,
		treatment = r1$Treatment_st,
		fert_code = r1$Fert_st,
		land_prep_method = r1$Tillage_st,
		leaf_N = r1$Leaf_N_per * 10,
		leaf_P = r1$Leaf_P_per * 10,
		leaf_K = r1$Leaf_K_per * 10,
		leaf_Ca = r1$Leaf_Ca_per * 10,
		leaf_Mg = r1$Leaf_Mg_per * 10,
		leaf_S = r1$Leaf_S_per * 10,
		leaf_B = r1$Leaf_B_ppm / 1000,   # ppm -> mg/g
		leaf_Fe = r1$Leaf_Fe_ppm / 1000,
		leaf_Cu = r1$Leaf_Cu_ppm / 1000,
		leaf_Mn = r1$Leaf_Mn_ppm / 1000,
		leaf_Zn = r1$Leaf_Zn_ppm / 1000,
		leaf_Al = r1$Leaf_Al_ppm / 1000,
		leaf_Na = r1$Leaf_Na_ppm / 1000,
		crop = "maize"
	)

	##### Process soils composite
	d2 <- data.frame(
		plot_id = as.character(r2$Plot_Idnum),
		date = r2$Year,
		rep = r2$Rep,
		treatment = gsub("-", "_", r2$Treatment_st),
		fert_code = gsub("-", "_", r2$Fert_st),
		land_prep_method = gsub("-", "_", r2$Tillage_st),
		soil_CEC = r2$TEC..meq.100g.,
		soil_pH = r2$pH_water,
		soil_SOM = r2$OM_percent, # already %
		soil_P = ifelse(!is.na(r2$M3.P_ppm), r2$M3.P_ppm, r2$Bray.I.P_ppm),
		p_method = ifelse(!is.na(r2$M3.P_ppm), "Mehlich3", ifelse(!is.na(r2$Bray.I.P_ppm), "Bray1", NA_character_)),
		soil_K = r2$M3.K_ppm,
		soil_S = r2$M3.S_ppm,
		soil_Ca = r2$M3.Ca_ppm,
		soil_Mg = r2$M3.Mg_ppm,
		soil_Na = r2$Na_ppm,
		soil_B = r2$M3.B_ppm,
		soil_Fe = r2$M3.Fe_ppm,
		soil_Mn = r2$M3.Mn_ppm,
		soil_Cu = r2$M3.Cu_ppm,
		soil_Zn = r2$M3.Zn_ppm,
		soil_Al = r2$M3.Al_ppm
	)

	soilmeta <- data.frame(variable = c("soil_K", "soil_S", "soil_Ca", "soil_Mg", "soil_Na", "soil_B", "soil_Fe", "soil_Mn", "soil_Cu", "soil_Zn", "soil_Al"), method = "Mehlich3")

	##### Process yield data
	d3 <- data.frame(
		plot_id = as.character(r3$Plot_Idnum),
		date = r3$Year,
		rep = r3$Rep,
		country = "United States",
		adm1 = "Illinois",
		location = "Belleville",
		site = "SIU Belleville Research Center",
		latitude = 38.519179,
		longitude = -89.843248,
		geo_from_source = FALSE,
		treatment = r3$Treatment_st,
		fert_code = r3$Fert_st,
		land_prep_method = r3$Tillage_st,
		yield = r3$Yield_kg_ha,
		crop = ifelse(grepl("Corn", r3$Crop), "maize", "soybean"),
		crop_rotation = ifelse(grepl("CC", r3$Rotation) & grepl("Corn", r3$Crop), "maize;maize",
			ifelse(grepl("CC", r3$Rotation) & grepl("Soy", r3$Crop), "soybean;soybean", "maize;soybean")),
		plant_height = r3$Height_in * 2.54, # inches -> cm
		plant_density = r3$Pop2_EOS_no_ac * 2.471, # plants/acre -> plants/ha
		plot_area = 6 * 0.3048 * 8 * 0.3048, # feet -> m2
		yield_moisture = r3$Moisture_pct,
		yield_isfresh = FALSE,
		on_farm = FALSE,
		is_survey = FALSE,
		yield_part = ifelse(grepl("Corn", r3$Crop), "grain", "seed")
	)

	d <- merge(d3, d1, by = c("date", "treatment", "fert_code", "land_prep_method", "plot_id", "rep", "crop"), all.x = TRUE, sort = FALSE)
	dd <- merge(d, d2, by = c("date", "treatment", "fert_code", "land_prep_method", "plot_id", "rep"), all.x = TRUE, sort = FALSE)

	c1 <- dd$date >= 1970 & dd$date <= 1973
	c2 <- dd$date >= 1974 & dd$date <= 1999
	c3 <- dd$date > 1999
	fc <- dd$fert_code

	dd$N_fertilizer <- ifelse(fc == "N_only" & c1, 140,
		ifelse(fc == "N_only" & (c2 | c3), 196,
		ifelse(fc == "NplusNPKst" & c1, 129 + 11,
		ifelse(fc == "NplusNPKst" & (c2 | c3), 179 + 17,
		ifelse(fc == "NPK" & c1, 140,
		ifelse(fc == "NPK" & (c2 | c3), 196,
		ifelse(fc == "NPKplusNPKst" & c1, 129 + 11,
		ifelse(fc == "NPKplusNPKst" & (c2 | c3), 179 + 17, 0))))))))

	dd$P_fertilizer <- ifelse(fc %in% c("NplusNPKst", "NPK") & c1, 25,
		ifelse(fc %in% c("NplusNPKst", "NPK") & c2, 39,
		ifelse(fc %in% c("NplusNPKst", "NPK") & c3, 24,
		ifelse(fc == "NPKplusNPKst" & c1, 14 + 10,
		ifelse(fc == "NPKplusNPKst" & c2, 25 + 14,
		ifelse(fc == "NPKplusNPKst" & c3, 24, 0))))))

	dd$K_fertilizer <- ifelse(fc == "NplusNPKst" & c1, 24,
		ifelse(fc == "NplusNPKst" & c2, 112,
		ifelse(fc == "NplusNPKst" & c3, 140,
		ifelse(fc == "NPK" & c1, 116,
		ifelse(fc == "NPK" & c2, 168,
		ifelse(fc == "NPK" & c3, 140,
		ifelse(fc == "NPKplusNPKst" & c1, 93 + 24,
		ifelse(fc == "NPKplusNPKst" & c2, 112 + 140,
		ifelse(fc == "NPKplusNPKst" & c3, 140, 0)))))))))

	dd$land_prep_method <- carobiner::replace_values(dd$land_prep_method,
		c("Conv", "Chisel", "No_till", "Alt"),
		c("conventional", "reduced tillage", "none", "tillage"))

	dd$fertilizer_type <- ifelse(dd$date > 2006 & grepl("NPKwNPK|NwNPK|NPK", dd$treatment), "urea;TSP;KCl",
		ifelse(dd$date <= 2006 & grepl("NPKwNPK|NwNPK|NPK", dd$treatment), "AN;TSP;KCl",
		ifelse(dd$date <= 2006 & grepl("^(AT|CT|NT|RT)_N$", dd$treatment), "AN",
		ifelse(dd$date > 2006 & grepl("^(AT|CT|NT|RT)_N$", dd$treatment), "urea", "none"))))

	dd$planting_date <- as.character(dd$date)
	dd$trial_id <- dd$planting_date
	dd$date <- dd$fert_code <- NULL

	dd$record_id <- seq_len(nrow(dd))
	dlong <- data.frame(
		record_id = dd$record_id,
		soil_P = dd$soil_P,
		method = dd$p_method
	)
	dlong <- dlong[!is.na(dlong$soil_P), ]
	dd$soil_P <- dd$p_method <- NULL

	carobiner::write_files(path, meta, dd, long=dlong, var_meta=soilmeta, notes=notes)
}
