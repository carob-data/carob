# R script for "carob"
# license: GPL (>=3)

## REJECTED
# This is a table of 257 inland valleys with soil, land use, crop areas and general management, from group interviews.
# There are no yields, households or fields, and there are no coordinates for the valleys (only the chiefdom is known).
# A similar dataset (doi:10.7910/DVN/GGML1R, drought in inland valleys) was rejected for the same reason.
# The script works and was checked, in case the authors can provide the coordinates.

## NEW VARIABLES
# valley_area, valley_width, valley_shape: size (ha), average width (m) and shape of the inland valley
# rice_area_wet, rice_area_dry, vegetable_area_wet, vegetable_area_dry, other_area_wet, other_area_dry: crop area in the valley (ha) in the wet (rainy) and dry season
# flood_regime: semi-permanent or seasonal
# flood_duration, water_table_duration: duration of flooding and of an emerging water table (days)
# drainage: drainage infrastructure in the village
# bunds: type of bunds in the valley
# population_density: of the village (people / km2)
# road_distance: distance between the inland valley and the road (km)
# road_type: type of road between the valley and the market
# land_access: is it easy to get access to land in the valley?
# ethnic_group: main ethnic group that grows crops in the valley
# percentage_men: percentage of the farmers in the valley who are men
# farming_mode: collective and/or individual use of the valley
# input_distance: distance class of the source of inputs
# production_objective: household consumption and/or market

carob_script <- function(path) {

"
Replication Data for: Diversity of Inland Valleys and Opportunities for Agricultural Development in Sierra Leone

Inland valleys are becoming increasingly important agricultural production areas for rural households in sub-Saharan Africa due to their relative high and secure water availability and soil fertility. In addition, inland valleys are important as water buffer and biodiversity hot spots and they provide local communities with forest, forage, and ﬁshing resources. As different inland-valley ecosystem functions may conflict with agricultural objectives, indiscriminate development should be avoided. This study aims to analyze the diversity of inland valleys in Sierra Leone and to develop guidelines for their sustainable use. Land use, biophysical and socio-economic data were analyzed on 257 inland valleys using spatial and multivariate techniques. Five cluster groups of inland valleys were identified: (i) semi-permanently flooded with good soil fertility, mostly under natural vegetation; (ii) semi-permanently flooded with very low soil fertility, abandoned by farmers; (iii) seasonally flooded with low soil fertility under low input levels, used for rainfed rice and off-season vegetables for household consumption and market; (iv) well drained with moderate soil fertility under medium input levels, used for rainfed rice and off-season vegetables for household consumption and market; and (v) well drained with moderate soil fertility under low input levels, used for household consumption. Soil fertility, hydrological regime, physical and market accessibility were the major factors affecting agricultural intensification of inland valleys. Opening up the areas in which inland valleys occur through improved roads and markets, and better water control through drainage infrastructures along with an integrated nutrient management would promote the sustainable agricultural use of inland valleys.
"

issues <- "
	The area of rice, vegetables and other crops in the rainy season is more than 5% larger than the area of the valley for 40 of the 257 valleys. Kept as reported.
	The source of irrigation water contradicts the water source of the crop. For the five valleys with supplemental irrigation it is 'none', and for 80 valleys where water comes only from rain there is a source. It was not used.
	The population density has some very high values (3571 people/km2 is the highest). Kept as reported.
"

notes <- "
	A record is an inland valley, which is also the trial_id. The data are from group interviews (5 to 20 farmers for each valley) in the rainy seasons of 2014 and 2015, so there are no households. The year of each interview is not in the source.
	There are no yield data.
	crop is rice for the 176 valleys with rice (99 of these also have vegetables or other crops, see the crop areas), and vegetable for 16 valleys without rice. It is NA for one valley (IV 205), where only other crops are grown.
	The 64 valleys that are not used for agriculture (natural vegetation or abandoned) have crop 'none'. Crop management is NA for these valleys, even if there is a value in the source.
	Available P (Bray-1) is in ppm according to the paper (the dictionary has %). Total N was converted from % to mg/kg.
	Soil samples were taken in January 2015, at 0-20 cm (paper).
	Districts are adm2 and chiefdoms are adm3. The chiefdom Niawa is in both districts: it is Niawa Lenga in Bo, and Niawa in Kenema.
	The coordinates of the valleys are not in the source. The coordinates are the centers of the chiefdoms (GADM 4.1). They replace earlier coordinates that were outside the chiefdom for 24 of the 26 names.
	NOT PROCESSED
	Rainf: annual rainfall is from a gridded product (ARC2, see the paper).
	Irr_scr: see issues.
"

	uri <- "doi:10.7910/DVN/YLUPSB"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "AfricaRice; SLARI",
		publication = "doi:10.1371/journal.pone.0180059",
		project = NA,
		carob_date = "2025-10-23",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[basename(ff) == "Diversity of Inland Valleys and Opportunities for Agricultural Development in Sierra Leone.csv"]
	r <- read.csv(f, na.strings=c("nd", "", "NA"))

	# the spelling of the chiefdoms is that of GADM
	chiefdoms <- c("Bagbe", "Boama", "Bumpeh", "Dama", "Gaura", "Gbo", "Gorama Mende", "Jiama-Bongor", "Kakua", "Kando Leppeama", "Komboya", "Koya", "Langrama", "Lugbu", "Malegohun", "Niawa", "Nomo", "Nongowa", "Selenga", "Simbaru", "Small Bo", "Tikonko", "Tunkia", "Valunia", "Wandor", "Wunde")

	d <- data.frame(
		trial_id = as.character(r$IV),
		country = "Sierra Leone",
		# district 1 is Bo, 2 is Kenema
		adm1 = c("Southern", "Eastern")[r$Dis],
		adm2 = c("Bo", "Kenema")[r$Dis],
		adm3 = chiefdoms[r$Chief],
		valley_area = r$Area,
		valley_width = r$Wid,
		valley_shape = c("U", "V", "flat", NA)[r$Shap],
		soil_sand = r$Sand,
		soil_clay = r$Clay,
		soil_SOC = r$OrgC,
		soil_P = r$Av.P,
		# % to mg/kg
		soil_N_total = r$TotN * 10000,
		soil_sample_date = "2015-01",
		depth_top = 0,
		depth_bottom = 20,
		land_use = c("agriculture", "natural vegetation", "abandoned")[r$Uses],
		flood_regime = c("semi-permanent", "seasonal")[r$Fd.reg],
		# weeks to days
		flood_duration = r$Fd.dur * 7,
		water_table_duration = r$Dur_emg_wt * 7,
		drainage = c("central drain", "minor drains", "none", NA)[r$Dr_inf],
		bunds = c("simple", "contour", "none")[r$Bunds],
		rice_area_wet = r$Ric_ar_rs,
		rice_area_dry = r$Ric_ar_ds,
		vegetable_area_wet = r$Veg_ar_rs,
		vegetable_area_dry = r$Veg_ar_ds,
		other_area_wet = r$Ot_ar_rs,
		other_area_dry = r$Ot_ar_ds,
		variety_type = c("improved", "local", "local;improved", NA)[r$Var],
		planting_method = c("direct seeding", "transplanting", NA)[r$Plant],
		# 1 is only rain, 2 is supplemental irrigation
		irrigated = r$Watsourc == 2,
		# 1 is mineral, 2 is mineral and organic, 3 is no fertilizer
		fertilizer_used = r$Soil_mgt %in% 1:2,
		OM_used = r$Soil_mgt == 2,
		population_density = r$P_dens,
		road_distance = r$Dist_road,
		market_distance = r$Dist.mkt,
		road_type = c("dirt road", "paved road", "path", NA)[r$Rd_qual],
		land_ownedby = c("family", "village", "individual", NA)[r$Ld_own],
		land_access = c("easy", "difficult", NA)[r$Ld_ac],
		ethnic_group = c("Limba", "Mende", "Temne")[r$Et_grp],
		percentage_men = r$P_men,
		farming_mode = c("collective", "individual", "collective;individual", NA)[r$Mod_exp],
		input_distance = c("village", "less than 25 km", "25 to 50 km", "51 to 100 km", "more than 100 km")[r$Sour_ipts],
		production_objective = c("household consumption", "household consumption;market", "market", NA)[r$Prd_obj],
		on_farm = TRUE,
		is_survey = TRUE,
		yield_part = "none",
		geo_from_source = FALSE
	)

	rice <- rowSums(d[, c("rice_area_wet", "rice_area_dry")], na.rm=TRUE) > 0
	vegetables <- rowSums(d[, c("vegetable_area_wet", "vegetable_area_dry")], na.rm=TRUE) > 0
	farmed <- d$land_use == "agriculture"
	# rice is the main crop. One farmed valley only has other crops, that are not specified
	d$crop <- ifelse(rice, "rice", ifelse(vegetables, "vegetable", ifelse(farmed, NA, "none")))
	d[!rice, c("variety_type", "planting_method", "irrigated")] <- NA
	d[!farmed, c("fertilizer_used", "OM_used")] <- NA

	# there is a Niawa in both districts
	d$adm3[d$adm2 == "Bo" & d$adm3 == "Niawa"] <- "Niawa Lenga"
	d$location <- d$adm3

	# centers of the chiefdoms, from geodata::gadm("SLE", level=3). geo_uncertainty is the distance to the farthest point of the chiefdom
	geo <- data.frame(
		adm3 = c("Bagbe", "Boama", "Bumpeh", "Dama", "Gaura", "Gbo", "Gorama Mende", "Jiama-Bongor", "Kakua", "Kando Leppeama", "Komboya", "Koya", "Langrama", "Lugbu", "Malegohun", "Niawa", "Niawa Lenga", "Nomo", "Nongowa", "Selenga", "Simbaru", "Small Bo", "Tikonko", "Tunkia", "Valunia", "Wandor", "Wunde"),
		longitude = c(-11.523, -11.472, -12.005, -11.15, -10.996, -11.839, -11.411, -11.613, -11.679, -11.271, -11.488, -11.299, -11.442, -11.863, -10.924, -11.348, -11.607, -10.925, -11.131, -11.722, -11.31, -11.365, -11.784, -11.17, -11.681, -11.364, -11.565),
		latitude = c(8.089, 7.951, 7.813, 7.748, 7.699, 8.08, 8.435, 7.766, 7.965, 7.995, 8.243, 7.612, 7.616, 7.679, 8.148, 7.731, 8.156, 7.547, 7.902, 8.109, 8.171, 7.853, 7.816, 7.473, 8.32, 8.284, 7.675),
		geo_uncertainty = c(12, 23, 28, 20, 20, 9, 21, 18, 19, 14, 16, 20, 12, 17, 16, 13, 13, 17, 26, 9, 12, 15, 19, 27, 23, 18, 23) * 1000,
		geo_source = "GADM 4.1, adm3"
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
