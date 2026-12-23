# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
An integrated approach for understanding the factors that facilitate or constrain the adoption of soil carbon enhancing practices in East Africa, Kenya and Ethiopia.

The survey data on soil carbon enhancing practices in Ethiopia is systematically organized in Microsoft Excel tables. The data entails general household characteristics, plot characteristics, crops grown, yield, practices implemented, inputs, livestock ownership, social capital, access to credit, access to extension services.

The survey was carried out in two watersheds, Yiser and Azugashube, covering 379 randomly sampled households (161 in Yiser and 218 in Azugashube) in mixed crop-livestock systems of Ethiopia.
"

issues <- "
	Some plots have tiny reported areas (0.0001-0.004 ha) paired with large harvests, producing extreme per-ha yields; kept as reported.
	Manure quantities in the main file use numeric local unit codes without kg conversions; OM_amount is omitted.
	Fertilizer applications (Fertlizer Usage.dta) are recorded at household level rather than plot level; per-ha rates are divided by total household cropped area.
"

notes <- "
	Watershed centroid coordinates (Azugashube, Yiser) were assigned externally because household GPS coordinates are not included (geo_from_source = FALSE).
	fert_quantity in Fertlizer Usage.dta is documented in the codebook as already in kg (not multiplied by 100 for Quintal rows); c_sold in Sale of Crops.dta is converted using unit_c (Quintal * 100 kg).
	Elemental N and P fertilizer rates are computed for households using only urea (46% N) and/or DAP (18% N, 20.1% P); households applying blended NPSB have NA elemental rates.
	NOT PROCESSED: Extension.dta, Fertility.dta, Livestock.dta (combined Sheep/Goat and Horse/Mule counts), Soil Carbon Practices.dta, Credit.dta, Group Membership.dta.
"

	uri <- "doi:10.7910/DVN/QTACSN"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIAT;HARAU",
		publication = NA,
		project = NA,
		carob_date = "2026-03-11",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "ETHIOPIA_SOIL_CARBON_ENHANCEMENT_PROJECT_2018_Main File.dta"]
	f2 <- ff[basename(ff) == "ETHIOPIA_SOIL_CARBON_ENHANCEMENT_PROJECT_2018-Crops and Land Info.dta"]
	f6 <- ff[basename(ff) == "ETHIOPIA_SOIL_CARBON_ENHANCEMENT_PROJECT_2018-Sale of Crops.dta"]
	f9 <- ff[basename(ff) == "ETHIOPIA_SOIL_CARBON_ENHANCEMENT_PROJECT_20180-Demographic Information.dta"]
	f10 <- ff[basename(ff) == "ETHIOPIA_SOIL_CARBON_ENHANCEMENT_PROJECT_20180-Fertlizer Usage.dta"]

	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	r6 <- carobiner::read.dta(f6)
	r9 <- carobiner::read.dta(f9)
	r10 <- carobiner::read.dta(f10)

	# Standardize Ethiopian crop names shared across r2 and r6
	fix_crop <- function(x) {
		p <- trimws(tolower(as.character(x)))
		p <- carobiner::replace_values(
			p,
			c("pepers", "berebere", "paper", "bananas", "barley (gebis)", "beet root (key sir)",
			  "cabbage (tikil gomen)", "local cabbage (gomen)", "chick peas (shimbra)",
			  "field peas (ater)", "fruit tree", "other fruits", "garlic (nech shinkurt)",
			  "girar", "wanza", "haricot bean (boloke)", "horse beans (bakela)",
			  "linseed (telba)", "inseed (telba)", "maize (bekolo)", "millet (dagussa)",
			  "onions (key shinkurt)", "potatoes", "sinar", "sorghum (mashila)",
			  "spinach (quosta)", "sunflower (suf)", "susbania", "wheat (durrah, sinde )",
			  "wheat (durrah, sinde)"),
			c("pepper", "pepper", "pepper", "banana", "barley", "beetroot",
			  "cabbage", "cabbage", "chickpea",
			  "pea", "fruit", "fruit", "garlic",
			  "unknown", "unknown", "common bean", "faba bean",
			  "flax", "flax", "maize", "finger millet",
			  "onion", "potato", "oats", "sorghum",
			  "spinach", "sunflower", "sesbania", "wheat",
			  "wheat"),
			must_have = FALSE
		)
		p
	}

	# Main File: household geography, interview date, and land preparation practices
	mnt_cols <- paste0("mnt_prac", 1:9)
	lp <- apply(r1[, mnt_cols], 1, function(v) {
		v <- trimws(as.character(v))
		out <- character(0)
		if (any(grepl("Contour tillage", v))) out <- c(out, "tillage")
		if (any(grepl("Minimum or zero tillage", v))) out <- c(out, "minimum tillage")
		if (any(grepl("Ridging", v))) out <- c(out, "ridge tillage")
		if (any(grepl("Strip cropping|Grass strips", v, ignore.case = TRUE))) out <- c(out, "strip tillage")
		if (length(out) == 0) NA_character_ else paste(unique(out), collapse = ";")
	})
	d1 <- data.frame(
		hhid = as.character(r1$KEY),
		adm2 = trimws(as.character(r1$Zone_0)),
		location = trimws(as.character(r1$SOC_sites)),
		interview_date = as.character(r1$today),
		age = as.numeric(r1$hh_age),
		farmer_gender = tolower(trimws(as.character(r1$gender))),
		hh_size = as.numeric(r1$hh_members),
		electricity = grepl("Yes", r1$electricity),
		fertilizer_used = grepl("Yes", r1$fert_use),
		OM_used = grepl("Yes", r1$manure_use),
		land_prep_method = lp
	)

	# Crops and Land Info: plot-level area, harvest, irrigation, residue %, soil texture
	irr_mat <- sapply(paste0("irr_c", 1:7), function(cl) trimws(tolower(as.character(r2[[cl]]))))
	crop_lc <- trimws(tolower(as.character(r2$crops_id)))
	is_irr <- sapply(seq_len(nrow(r2)), function(i) {
		v <- irr_mat[i, ]
		v <- v[!is.na(v) & v != "" & v != "none"]
		if (length(v) == 0) FALSE else crop_lc[i] %in% v
	})
	d2 <- data.frame(
		hhid = as.character(r2$PARENTKEY),
		plot_id = as.character(r2$plot_id7),
		crop = fix_crop(r2$crops_id),
		field_size = as.numeric(r2$landsizeHa),
		harv_kg = as.numeric(r2$QuantityHarvested),
		irrigated = is_irr,
		previous_crop_residue_perc = as.numeric(r2$proportion1),
		soil_texture = carobiner::replace_values(tolower(trimws(as.character(r2$soil))), "sandy", "sand", must_have = FALSE),
		landscape_position = tolower(trimws(as.character(r2$slope))),
		land_tenure = tolower(trimws(as.character(r2$tenure)))
	)
	d2 <- d2[!is.na(d2$field_size) & d2$field_size > 0, ]
	d2$yield <- d2$harv_kg / d2$field_size
	d2$harv_kg <- NULL
	hh_area <- aggregate(field_size ~ hhid, data = d2, FUN = sum)
	names(hh_area)[2] <- "cropland"

	# Sale of Crops: household x crop marketable quantity (converted to kg) and unit price (ETB/kg)
	sold_kg <- ifelse(grepl("Quintal", r6$unit_c), as.numeric(r6$c_sold) * 100,
	           ifelse(grepl("Kilogram", r6$unit_c), as.numeric(r6$c_sold), NA_real_))
	unit_price <- ifelse(grepl("Quintal", r6$unit_c), as.numeric(r6$c_price) / 100,
	              ifelse(grepl("Kilogram", r6$unit_c), as.numeric(r6$c_price), NA_real_))
	d3 <- data.frame(
		hhid = as.character(r6$PARENT_KEY),
		crop = fix_crop(r6$c_id),
		sold_kg = sold_kg,
		crop_price = unit_price
	)
	d3 <- d3[!is.na(d3$sold_kg) & d3$sold_kg > 0, ]
	d3_sold <- aggregate(sold_kg ~ hhid + crop, data = d3, FUN = sum)
	d3_price <- aggregate(crop_price ~ hhid + crop, data = d3, FUN = function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE), na.action = stats::na.pass)
	d3 <- merge(d3_sold, d3_price, by = c("hhid", "crop"), all = TRUE)

	# Demographic Information: household head civil status and education
	d4 <- data.frame(
		hhid = as.character(r9$PARENT_KEY),
		civil_status = tolower(trimws(as.character(r9$marital))),
		education = trimws(as.character(r9$education))
	)
	d4 <- d4[!duplicated(d4$hhid), ]

	# Fertilizer Usage: fert_quantity is already in kg per codebook
	ft <- trimws(as.character(r10$fertilizer_id))
	ft <- carobiner::replace_values(ft, c("Urea", "Lime"), c("urea", "lime"), must_have = FALSE)
	f_price <- ifelse(grepl("Quintal", r10$unit_fert), as.numeric(r10$fert_price) / 100,
	           ifelse(grepl("Kilogram", r10$unit_fert), as.numeric(r10$fert_price), NA_real_))
	fq <- as.numeric(r10$fert_quantity)
	d5 <- data.frame(
		hhid = as.character(r10$PARENT_KEY),
		fertilizer_type = ft,
		fert_kg = ifelse(ft == "lime", 0, fq),
		lime_kg = ifelse(ft == "lime", fq, 0),
		N_kg = ifelse(ft == "urea", fq * 0.46, ifelse(ft == "DAP", fq * 0.18, ifelse(ft == "lime", 0, NA_real_))),
		P_kg = ifelse(ft == "DAP", fq * 0.201, ifelse(ft %in% c("urea", "lime"), 0, NA_real_)),
		K_kg = ifelse(ft %in% c("urea", "DAP", "lime"), 0, NA_real_),
		fertilizer_price = f_price
	)
	sum_strict <- function(x) if (any(is.na(x))) NA_real_ else sum(x)
	d5_t <- aggregate(fertilizer_type ~ hhid, data = d5, FUN = function(x) paste(unique(na.omit(x)), collapse = ";"))
	d5_q <- aggregate(cbind(fert_kg, lime_kg) ~ hhid, data = d5, FUN = function(x) sum(x, na.rm = TRUE))
	d5_npk <- aggregate(cbind(N_kg, P_kg, K_kg) ~ hhid, data = d5, FUN = sum_strict, na.action = stats::na.pass)
	d5_p <- aggregate(fertilizer_price ~ hhid, data = d5, FUN = function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE), na.action = stats::na.pass)
	d5 <- Reduce(function(a, b) merge(a, b, by = "hhid", all = TRUE), list(d5_t, d5_q, d5_npk, d5_p))
	d5 <- merge(d5, hh_area, by = "hhid", all.x = TRUE)
	ok_c <- !is.na(d5$cropland) & d5$cropland > 0
	d5$fertilizer_amount <- ifelse(ok_c & d5$fert_kg > 0, d5$fert_kg / d5$cropland, NA_real_)
	d5$lime <- ifelse(ok_c & d5$lime_kg > 0, d5$lime_kg / d5$cropland, NA_real_)
	d5$N_fertilizer <- ifelse(ok_c, d5$N_kg / d5$cropland, NA_real_)
	d5$P_fertilizer <- ifelse(ok_c, d5$P_kg / d5$cropland, NA_real_)
	d5$K_fertilizer <- ifelse(ok_c, d5$K_kg / d5$cropland, NA_real_)
	d5 <- d5[, c("hhid", "fertilizer_type", "fertilizer_amount", "lime", "N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_price")]

	# Merge plot table with household & sales tables
	d <- merge(d2, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, hh_area, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)

	# Compute marketable yield (kg/ha) from household crop sales / total household area of that crop
	crop_area <- aggregate(field_size ~ hhid + crop, data = d, FUN = sum)
	names(crop_area)[3] <- "crop_area_ha"
	d <- merge(d, crop_area, by = c("hhid", "crop"), all.x = TRUE)
	d$yield_marketable <- ifelse(!is.na(d$sold_kg) & !is.na(d$crop_area_ha) & d$crop_area_ha > 0, d$sold_kg / d$crop_area_ha, NA_real_)
	d$sold_kg <- d$crop_area_ha <- NULL

	# Watershed coordinates (Ethiopia)
	d$longitude <- ifelse(grepl("Azugashube", d$location), 37.6687, ifelse(grepl("Yiser", d$location), 38.7435, NA_real_))
	d$latitude <- ifelse(grepl("Azugashube", d$location), 7.29053, ifelse(grepl("Yiser", d$location), 9.03765, NA_real_))
	d <- d[!is.na(d$longitude), ]

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "wheat", "barley", "teff", "sorghum", "finger millet", "oats")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "faba bean", "chickpea", "pea", "flax", "sunflower")] <- "seed"
	d$yield_part[d$crop %in% c("potato")] <- "tubers"
	d$yield_part[d$crop %in% c("beetroot", "carrot")] <- "roots"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop %in% c("cabbage", "spinach", "gesho", "sesbania")] <- "leaves"
	d$yield_part[d$crop %in% c("tomato", "pepper", "banana", "lemon", "mango", "orange", "papaya", "fruit")] <- "fruit"
	d$yield_part[d$crop == "enset"] <- "stems"
	d$yield_part[d$crop == "eucalyptus"] <- "wood"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$country <- "Ethiopia"
	d$currency <- "ETB"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$yield_isfresh <- TRUE
	d$trial_id <- paste(d$hhid, seq_len(nrow(d)), sep = "_")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
