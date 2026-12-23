# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Tamasa APS Ethiopia 2016 Agronomy Panel Survey

Agronomy panel survey and replicated crop-cut data (maize and other crops) collected across Ethiopian maize-growing zones in 2015 (Bako, CSA, EIAR baseline surveys with soil analysis) and 2016 (Meher season plot survey) under the TAMASA project.
"

issues <- "
	Total inorganic fertilizer quantities in Bako/CSA/EIAR are reported without per-product splits when multiple fertilizers (e.g. DAP;urea, NPS;urea) are used; elemental NPK rates are computed only when a single known fertilizer (urea or DAP) is applied.
	Some CSA inorganic fertilizer values (up to 54,167) and Meher plot yields (maize up to 40 t/ha) are extreme as reported; kept as reported.
"

notes <- "
	16 m2 quadrant stand counts (Bako, CSA) and cob counts (EIAR) are scaled to per-ha (* 10000 / 16 = 625); Bako 4m x 4m crop-cut plot area is recorded as 16 m2, and CSA/EIAR/Meher field areas in ha as field_size.
	Soil EC values (29-47 uS/cm despite dS/m header) are converted to mS/cm (/ 1000); soil_N converted from % to mg/kg (* 10000).
	Missing GPS coordinates in Meher 2016 are filled from geocoded kebele centroids or GADM 4.1 woreda centroids (geo_from_source = FALSE).
	NOT PROCESSED: TAMASA_ET_APS_ALL_PLOTS_Belg_2016.xlsx and TAMASA_ET_APS_FOCAL_PLOT_2016.xlsx.
"

	uri <- "hdl:11529/10548305"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "TAMASA",
		carob_date = "2025-08-05",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "ET_BAko agronomy data_2015_02Jun17 (Blurred).xlsx"]
	f2 <- ff[basename(ff) == "ET_Baseline_CSA_2015_02Jun17 (Blurred).xlsx"]
	f3 <- ff[basename(ff) == "ET_Baseline_EIAR_2015 (Blurred).xlsx"]
	f4 <- ff[basename(ff) == "TAMASA_ET_APS_ALL_PLOTS_Meher_2016.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet = "Raw_Data", fix_names = TRUE, na = ".")
	r2 <- carobiner::read.excel(f2, sheet = "Revised_data", fix_names = TRUE, na = ".")
	r3 <- carobiner::read.excel(f3, sheet = "Revised_data", fix_names = TRUE, na = c(".", "n/a"))
	r4 <- carobiner::read.excel(f4, sheet = "Prod&family labor_Meher_2016", col_types = "text")
	r41 <- carobiner::read.excel(f4, sheet = "Characterstics_all_plots_2016")

	# 1. Bako 2015 crop-cuts + soil
	d1 <- data.frame(
		hhid = paste0("Bako_", seq_len(nrow(r1))),
		trial_id = "Bako",
		plot_id = as.character(r1$plot.ID),
		location = gsub("\r\n", "", trimws(as.character(r1$Name.of.the.Village))),
		latitude = as.numeric(r1$Section_D._gps_latitude),
		longitude = as.numeric(r1$Section_D._gps_longitude),
		elevation = as.numeric(r1$Section_D._gps_altitude),
		planting_date = as.character(as.Date(r1$Planting.Date)),
		variety = gsub("\r\n| ", "", as.character(r1$Type.of.Variety)),
		variety_type = tolower(trimws(as.character(r1$Seed.type.Local.vs.Improved))),
		previous_crop = tolower(trimws(as.character(r1$Previous.precursor.crop))),
		crop = "maize",
		yield = as.numeric(r1$Average.yield.kg.ha.or.Q1.Q2.2),
		yield_moisture = rowMeans(r1[, c("Moisture.content.99", "Moisture.content.111")], na.rm = TRUE),
		farmer_gender = tolower(trimws(as.character(r1$Sex))),
		land_prep_method = tolower(trimws(as.character(r1$Land.Preparation.Method))),
		planting_method = gsub("Open_furrow_cover", "direct seeding", as.character(r1$Planting.Method)),
		fertilizer_used = ifelse(grepl("Yes", r1$Section_D.inorg_fertilizer), TRUE, ifelse(grepl("No", r1$Section_D.inorg_fertilizer), FALSE, NA)),
		fertilizer_type = as.character(r1$Type.of.Inorganic.Fertilizer),
		fertilizer_amount = as.numeric(r1$Amount.of.Inorganic.Fertilizer.kg),
		house_distance = as.numeric(r1$Farm.Distance.to.Home),
		soil_type = as.character(r1$Soil.type),
		soil_color = as.character(r1$Soil.colour),
		intercrops = gsub("Haricot bean", "common bean", as.character(r1$Intercropping.with.legume)),
		crop_rotation = as.character(r1$Crop.Rotation.with),
		plant_density = as.numeric(r1$Average.Number.of.crop.stand.16m2) * 10000 / 16, # 16 m2 -> plants/ha
		previous_crop_residue_perc = rowMeans(r1[, c("pct.crop.residue.cover.Q1", "pct.crop.residue.cover.Q2")], na.rm = TRUE),
		disease_incidence = as.character(r1$Average.pct.Disease.Q1),
		weed_cover = as.numeric(r1$Average.pct.weed.cover),
		plot_area = as.numeric(r1$Harvested.Area.4m.4m), # m2 (16 m2)
		crop_cut = TRUE,
		soil_SOC = as.numeric(r1$Carbon.pct),
		soil_pH = as.numeric(r1$pH),
		soil_Al = as.numeric(r1$Al.mg.kg.1),
		soil_Ca = as.numeric(r1$Ca.mg.kg.1),
		soil_EC = as.numeric(r1$EC.S.dS.m) / 1000, # uS/cm -> mS/cm
		soil_S = as.numeric(r1$S.mg.kg.1),
		soil_Mn = as.numeric(r1$Mn.mg.kg.1),
		soil_P = as.numeric(r1$P.mg.kg.1),
		soil_Zn = as.numeric(r1$Zn.mg.kg.1),
		soil_K = as.numeric(r1$K.mg.kg.1),
		soil_Mg = as.numeric(r1$Mg.mg.kg.1),
		soil_Na = as.numeric(r1$Na.mg.kg.1),
		soil_Fe = as.numeric(r1$Fe.mg.kg.1),
		soil_B = as.numeric(r1$Boron.mg.kg.1),
		soil_N = as.numeric(r1$Nitrogen.pct) * 10000
	)
	d1$yield_moisture[is.nan(d1$yield_moisture)] <- NA
	d1$previous_crop_residue_perc[is.nan(d1$previous_crop_residue_perc)] <- NA

	# 2. CSA 2015 baseline crop-cuts + soil
	d2 <- data.frame(
		hhid = paste0("CSA_", seq_len(nrow(r2))),
		trial_id = "CSA",
		farmer_gender = tolower(trimws(as.character(r2$Gender))),
		latitude = as.numeric(r2$latitude),
		longitude = as.numeric(r2$longitude),
		elevation = as.numeric(r2$altitude),
		variety_type = tolower(trimws(as.character(r2$Type.of.variety))),
		variety = gsub("\r\n| ", "", as.character(r2$Name.of.variety)),
		crop = "maize",
		field_size = as.numeric(r2$Field.area.ha),
		OM_used = ifelse(grepl("Yes", r2$Fertilizer.type.organic), TRUE, ifelse(grepl("No", r2$Fertilizer.type.organic), FALSE, NA)),
		fertilizer_used = ifelse(grepl("Yes", r2$Fertilizer.type.inorganic), TRUE, ifelse(grepl("No", r2$Fertilizer.type.inorganic), FALSE, NA)),
		fertilizer_amount = as.numeric(r2$amount.of.Inorganic.fertilizer),
		OM_amount = as.numeric(r2$amount.of.organic.fertilizer),
		plant_density = as.numeric(r2$Number.of.crop.stands.16m2) * 10000 / 16, # 16 m2 -> plants/ha
		yield = as.numeric(r2$Moisture.adjusted.grain.yield.kg.ha),
		planting_date = "2015",
		crop_cut = TRUE,
		soil_SOC = as.numeric(r2$Carbon.pct),
		soil_pH = as.numeric(r2$pH),
		soil_Al = as.numeric(r2$Al.mg.kg),
		soil_Ca = as.numeric(r2$Ca.mg.kg),
		soil_EC = as.numeric(r2$EC.S.dS.m) / 1000,
		soil_S = as.numeric(r2$S.mg.kg),
		soil_Mn = as.numeric(r2$Mn.mg.kg),
		soil_P = as.numeric(r2$P.mg.kg),
		soil_Zn = as.numeric(r2$Zn.mg.kg),
		soil_Mg = as.numeric(r2$Mg.mg.kg),
		soil_K = as.numeric(r2$K.mg.kg),
		soil_Na = as.numeric(r2$Na.mg.kg),
		soil_Fe = as.numeric(r2$Fe.mg.kg),
		soil_B = as.numeric(r2$Boron.mg.kg),
		soil_N = as.numeric(r2$Nitrogen.pct) * 10000
	)

	# 3. EIAR 2015 baseline crop-cuts + soil
	d3 <- data.frame(
		hhid = paste0("EIAR_", seq_len(nrow(r3))),
		trial_id = "EIAR",
		farmer_gender = tolower(trimws(as.character(r3$Gender))),
		latitude = as.numeric(r3$Latitude),
		longitude = as.numeric(r3$Longitude),
		elevation = as.numeric(r3$Altitude),
		variety_type = tolower(trimws(as.character(r3$Type.of.variety))),
		variety = gsub("\r\n| ", "", as.character(r3$Name.of.variety)),
		crop = "maize",
		field_size = as.numeric(r3$Field_area.ha),
		OM_used = ifelse(grepl("Yes", r3$Fertilizer.type.organic), TRUE, ifelse(grepl("No", r3$Fertilizer.type.organic), FALSE, NA)),
		fertilizer_used = ifelse(grepl("Yes", r3$Fertilizer.type.inorganic), TRUE, ifelse(grepl("No", r3$Fertilizer.type.inorganic), FALSE, NA)),
		fertilizer_amount = as.numeric(r3$amount.of.Inorganic.fertilizer),
		OM_amount = as.numeric(r3$Org_fert_qty),
		yield = rowMeans(r3[, c("Quadrant.1.Grain.yield.kg.ha", "Quadrant.2.Grain.yield.kg.ha", "Quadrant.3.Grain.yield.kg.ha")], na.rm = TRUE),
		cob_density = rowMeans(r3[, c("Quadrats.1.num_cobs.16m2", "Quadrats.2.num_cobs.16m2")], na.rm = TRUE) * 10000 / 16, # 16 m2 -> cobs/ha
		planting_date = "2015",
		crop_cut = TRUE,
		soil_SOC = as.numeric(r3$Carbon.pct),
		soil_pH = as.numeric(r3$pH),
		soil_Al = as.numeric(r3$Al.mg.kg),
		soil_Ca = as.numeric(r3$Ca.mg.kg),
		soil_EC = as.numeric(r3$EC.S.dS.m) / 1000,
		soil_S = as.numeric(r3$S.mg.kg),
		soil_Mn = as.numeric(r3$Mn.mg.kg),
		soil_P = as.numeric(r3$P.mg.kg),
		soil_Zn = as.numeric(r3$Zn.mg.kg),
		soil_K = as.numeric(r3$K.mg.kg),
		soil_Mg = as.numeric(r3$Mg.mg.kg),
		soil_Na = as.numeric(r3$Na.mg.kg),
		soil_Fe = as.numeric(r3$Fe.mg.kg),
		soil_B = as.numeric(r3$Boron.mg.kg),
		soil_N = as.numeric(r3$Nitrogen.pct) * 10000
	)
	d3$yield[is.nan(d3$yield)] <- NA
	d3$cob_density[is.nan(d3$cob_density)] <- NA

	d <- carobiner::bindr(d1, d2, d3)
	d$crop_rotation <- ifelse(!is.na(d$crop_rotation), paste("maize", d$crop_rotation, sep = ";"), d$crop_rotation)
	d$crop_rotation <- tolower(gsub(", ", ";", d$crop_rotation))
	d$crop_rotation <- gsub("other", "unknown", d$crop_rotation)
	d$crop_rotation <- gsub("vegetables", "vegetable", d$crop_rotation)
	d$crop_rotation <- gsub("beans", "common bean", d$crop_rotation)

	# 4. TAMASA Meher 2016 all-plots survey
	c7a_raw <- trimws(as.character(r4$c7a))
	c7a_raw[c7a_raw %in% c("", "NA", ".", "missing", "Missing")] <- NA
	d4 <- data.frame(
		hhid = as.character(r4$hhid),
		trial_id = as.character(r4$hhid),
		adm1 = as.character(r4$region),
		adm2 = as.character(r4$zone),
		adm3 = as.character(r4$woreda),
		location = as.character(r4$kebele),
		plot_id = as.character(r4$plotid),
		irrigated = ifelse(grepl("no", tolower(r4$c1)), FALSE, ifelse(grepl("yes", tolower(r4$c1)), TRUE, NA)),
		crop = ifelse(grepl("Other", r4$c3a) & !is.na(r4$c3a_other), r4$c3a_other, r4$c3a),
		harv_kg = as.numeric(c7a_raw),
		previous_crop = as.character(r4$c9),
		planting_date = "2016",
		crop_cut = FALSE
	)
	d41 <- data.frame(
		hhid = as.character(r41$hhid),
		adm1 = as.character(r41$region),
		adm2 = as.character(r41$zone),
		adm3 = as.character(r41$woreda),
		location = as.character(r41$kebele),
		plot_id = as.character(r41$plotid),
		field_size = as.numeric(r41$p1),
		house_distance = as.numeric(r41$p2)
	)
	d4 <- merge(d4, d41, by = c("hhid", "adm1", "adm2", "adm3", "location", "plot_id"), all.x = TRUE)
	d4$yield <- ifelse(!is.na(d4$field_size) & d4$field_size > 0, d4$harv_kg / d4$field_size, NA_real_)
	d4$harv_kg <- NULL

	d <- carobiner::bindr(d, d4)
	d <- d[!is.na(d$yield) & d$yield > 0, ]

	# Standardize crop and previous_crop
	fix_et_crop <- function(x) {
		p <- carobiner::fix_name(x, "lower")
		p <- gsub("field peas /ater", "pea", p)
		p <- gsub("nigerseed / nug", "niger", p)
		p <- gsub("chat \\(khat/miraa\\)", "khat", p)
		p <- gsub("sweet potato", "sweetpotato", p)
		p <- gsub("haricot bean", "common bean", p)
		p <- gsub("sugar cane", "sugarcane", p)
		p <- gsub("faba beans", "faba bean", p)
		p <- gsub("durum wheat|bread wheat", "wheat", p)
		p <- gsub("other root/veg|vegetables", "vegetable", p)
		p <- gsub("tarrow|taro\\(godere\\)|tarro|taro/godere", "taro", p)
		p <- gsub("desi chickpea", "chickpea", p)
		p <- gsub("enset\\+|enser", "enset", p)
		p <- gsub("soya bean", "soybean", p)
		p <- gsub("linseed", "flax", p)
		p <- gsub("mixed teff|white teff|red teff", "teff", p)
		p <- gsub("other legume", "legume", p)
		p <- gsub("other cereal", "cereal", p)
		p <- gsub("^beans$", "common bean", p)
		p[p %in% c("other perennial crop", "missing", "")] <- NA
		p
	}
	d$crop <- fix_et_crop(d$crop)
	d$previous_crop <- fix_et_crop(d$previous_crop)
	d$previous_crop[grepl("other|otherfodder", d$previous_crop)] <- "unknown"

	# Standardize fertilizer_type (compute NPK only for single known fertilizers)
	ft <- carobiner::fix_name(d$fertilizer_type)
	ft <- gsub(",|, | ,| & |&|-| and ", ";", ft)
	ft <- gsub("Urea|UREA|URE", "urea", ft)
	ft <- gsub("NSP", "NPS", ft)
	ft <- gsub("SPS", "SSP", ft)
	ft <- gsub("\\s*\\.\\s*", "", ft)
	ft <- gsub("\\s*;\\s*|;+", ";", ft)
	ft <- gsub("^;|;$", "", trimws(ft))
	ft[ft == ""] <- NA
	d$fertilizer_type <- ft

	d$N_fertilizer <- ifelse(d$fertilizer_type == "urea", d$fertilizer_amount * 0.46,
	                  ifelse(d$fertilizer_type == "DAP", d$fertilizer_amount * 0.18,
	                  ifelse(d$fertilizer_used %in% FALSE, 0, NA_real_)))
	d$P_fertilizer <- ifelse(d$fertilizer_type == "DAP", d$fertilizer_amount * 0.201,
	                  ifelse(d$fertilizer_type == "urea" | d$fertilizer_used %in% FALSE, 0, NA_real_))
	d$K_fertilizer <- ifelse(d$fertilizer_type %in% c("urea", "DAP") | d$fertilizer_used %in% FALSE, 0, NA_real_)

	# Georeference missing Meher 2016 coordinates
	d$geo_from_source <- !is.na(d$longitude) & !is.na(d$latitude)
	d$location <- gsub("Tullu Sangota", "Tulu Sangota", d$location)
	geo <- data.frame(
		location = c("Gambela Tare", "Ongobo Bakanisa", "Sombo Kejo", "Bari abbo", "Tulu Sangota", "Saden Kite", "cheka dimtu", "Oda Haro", "Babo", "Tikur Balto", "Goro Seden", "Soyoadami", "Waktola", "Kejelo", "Bechera, wayu"),
		long = c(37.0167, 36.9925, 36.9820, 37.08, 38.6500, 37.14, 37.0333, 35.16667, 37.0158, 37.244861, 37.210083, 37.1940, 37.033, 36.7949, 39.1167),
		lat = c(9.0667, 9.0992, 9.1700, 9.12, 9.3167, 9.12, 9.0667, 9.56667, 7.7197, 7.669250, 7.67665, 7.7260, 8.2500, 7.7060, 9.0167)
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)
	miss <- is.na(d$longitude) | is.na(d$latitude)
	d$longitude[miss] <- d$long[miss]
	d$latitude[miss] <- d$lat[miss]
	d$geo_source[miss & !is.na(d$long)] <- "Google Maps"
	d$lat <- d$long <- NULL

	geo1 <- data.frame(
		adm3 = c("Kersa", "Omo Nada", "Sekoru", "Tiro Afeta", "Bako Tibe"),
		lon = c(37.0021, 37.2238, 37.4460, 37.2628, 37.1510),
		lat = c(7.7676, 7.5385, 8.0053, 7.9720, 9.0841),
		geo_uncertainty = c(25576, 29464, 44137, 25579, 18615),
		geo_s = "GADM 4.1, adm3"
	)
	d <- merge(d, geo1, by = "adm3", all.x = TRUE)
	miss <- is.na(d$longitude) | is.na(d$latitude)
	d$longitude[miss] <- d$lon[miss]
	d$latitude[miss] <- d$lat[miss]
	d$geo_source[miss & !is.na(d$lon)] <- d$geo_s[miss & !is.na(d$lon)]
	d$lat <- d$lon <- d$geo_s <- NULL
	d <- d[!is.na(d$latitude) & !is.na(d$longitude), ]

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "wheat", "barley", "teff", "sorghum", "millet", "oats", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "faba bean", "chickpea", "pea", "soybean", "flax", "niger", "coffee", "legume", "sesame", "sunflower", "rapeseed", "fenugreek")] <- "seed"
	d$yield_part[d$crop %in% c("potato")] <- "tubers"
	d$yield_part[d$crop %in% c("sweetpotato", "taro", "cassava", "carrot", "beetroot")] <- "roots"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop %in% c("cabbage", "kale", "khat", "vegetable")] <- "leaves"
	d$yield_part[d$crop %in% c("tomato", "pepper", "banana", "avocado", "mango", "orange", "papaya")] <- "fruit"
	d$yield_part[d$crop %in% c("sugarcane", "enset")] <- "stems"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$country <- "Ethiopia"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d <- unique(d)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
