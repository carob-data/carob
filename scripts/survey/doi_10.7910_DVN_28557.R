# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Malawi Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Baseline Evaluation Survey

As part of the US government's Feed the Future initiative that aims to address global hunger and food security issues in sub-Saharan Africa, the US Agency for International Development is supporting three multi-stakeholder agricultural research projects under Africa Research In Sustainable Intensification for the Next Generation (Africa RISING - AR) program. The overall aim of the program is to transform agricultural systems through sustainable intensification projects in Ghana, Tanzania, Malawi, Ethiopia and (potentially) Zambia. In Malawi, the project (led by IITA) will be supporting cereal-based Farming Systems. The International Food Policy Research Institute (IFPRI) leads the monitoring and evaluation (M&E) activities of the AR program. As part of the M&E activities in Malawi, IFPRI contracted Invest in Knowledge Initiative (IKI) to conduct baseline household and community surveys in Ntcheu and Dedza districts. The main objective of this survey is to collect high-quality baseline household data to support the M&E activities of the AR program in Malawi.
"

issues <- "
	Local harvest/input units without documented kg equivalents (e.g. Ox-cart, Football field) are left NA.
	Some plots have very small reported areas paired with large harvests, producing extreme per-ha yields; kept as reported.
	Exact NPK/compound fertilizer grades are not reported per plot; N/P/K_fertilizer are computed only for urea-only and no-fertilizer plots.
"

notes <- "
	Community GPS coordinates and elevation are joined from 001_com_sec_a1.dta (geo_from_source = TRUE).
	Parcel/plot/crop modules are merged explicitly by hhid, field_id, season, and crop; planted crop area is stored in field_size (ha).
	Local weight units are converted to kg (50kg/90kg bags, Bucket/Tin 16.5 kg, Plate 0.32 kg, Unit/Piece 0.40 kg, Heap/Bale 0.10 kg, Cane/Basket 0.14 kg, Cup 0.06 kg, Sachet 0.025 kg).
	NOT PROCESSED: Community modules (002-016_com_sec_*) and Household socio-economic/anthropometry/food-security modules (Sections C, D, G3, I-V).
"

	uri <- "doi:10.7910/DVN/28557"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=8,
		data_organization = "IFPRI",
		publication = NA,
		project = "Africa RISING",
		carob_date = "2026-03-30",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "001_com_sec_a1.dta"]
	f2 <- ff[basename(ff) == "001_sec_a.dta"]
	f4 <- ff[basename(ff) == "002_sec_b.dta"]
	f10 <- ff[basename(ff) == "005_sec_e.dta"]
	f12 <- ff[basename(ff) == "006_sec_f.dta"]
	f14 <- ff[basename(ff) == "007_sec_g1_1to10.dta"]
	f16 <- ff[basename(ff) == "008_sec_g2_1to14.dta"]
	f20 <- ff[basename(ff) == "010_sec_g4_1to12b_1.dta"]
	f22 <- ff[basename(ff) == "011_sec_h.dta"]

	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	r4 <- carobiner::read.dta(f4)
	r10 <- carobiner::read.dta(f10)
	r12 <- carobiner::read.dta(f12)
	r14 <- carobiner::read.dta(f14)
	r16 <- carobiner::read.dta(f16)
	r20 <- carobiner::read.dta(f20)
	r22 <- carobiner::read.dta(f22)

	# Helper to convert Malawi survey local units to kg
	to_kg <- function(qty, unit) {
		u <- as.character(unit)
		ifelse(grepl("Kilogram", u), qty,
		ifelse(grepl("Gram", u), qty / 1000,
		ifelse(grepl("50kg", u), qty * 50,
		ifelse(grepl("90kg", u), qty * 90,
		ifelse(grepl("Bucket/Tin", u), qty * 16.5,
		ifelse(grepl("Unit or Piece", u), qty * 0.40,
		ifelse(grepl("Plate", u), qty * 0.32,
		ifelse(grepl("Cane/Basket", u), qty * 0.14,
		ifelse(grepl("Heap|Bale", u), qty * 0.10,
		ifelse(grepl("Cup", u), qty * 0.06,
		ifelse(grepl("Sachet/tube", u), qty * 0.025, NA_real_)))))))))))
	}
	to_ha <- function(qty, unit) {
		u <- as.character(unit)
		ifelse(grepl("Acre", u), qty * 0.4046863,
		ifelse(grepl("M2", u), qty / 10000,
		ifelse(grepl("Hectare", u), qty, NA_real_)))
	}

	# Community geography + household geography
	d11 <- data.frame(
		adm1 = as.character(r1$ca1),
		adm2 = as.character(r1$ca2),
		adm3 = as.character(r1$ca3),
		location = as.character(r1$ca4),
		latitude = as.numeric(r1$ca5a),
		longitude = as.numeric(r1$ca5b),
		elevation = as.numeric(r1$ca5c)
	)
	d11 <- d11[!duplicated(paste(d11$adm1, d11$adm2, d11$adm3, d11$location)), ]
	d12 <- data.frame(
		hhid = as.character(r2$hhid),
		adm1 = as.character(r2$a1),
		adm2 = as.character(r2$a2),
		adm3 = as.character(r2$a3),
		location = as.character(r2$a4)
	)
	d1 <- merge(d12, d11, by = c("adm1", "adm2", "adm3", "location"), all.x = TRUE)
	d1 <- d1[!is.na(d1$latitude) & !is.na(d1$longitude), ]

	# Household head demographics (one row per household)
	d2 <- data.frame(
		hhid = as.character(r4$hhid),
		sex = tolower(trimws(as.character(r4$b3))),
		age = as.numeric(r4$b4a),
		education = trimws(as.character(r4$b6)),
		civil_status = tolower(trimws(as.character(r4$b10)))
	)
	d2 <- d2[!duplicated(d2$hhid), ]

	# Parcel-level characteristics (Section E)
	p_ha <- to_ha(r10$e3a, r10$e3b)
	irr_m <- ifelse(is.na(r10$e10a), as.character(r10$e10b), as.character(r10$e10a))
	d3 <- data.frame(
		hhid = as.character(r10$hhid),
		field_id = as.character(r10$parcelid),
		cropland_used = p_ha,
		farmland_owned = ifelse(grepl("Yes", r10$e4), p_ha, NA_real_),
		irrigated = ifelse(is.na(irr_m), NA, grepl("irrigation|Multiple", irr_m)),
		irrigation_method = ifelse(grepl("Surface", irr_m), "surface", ifelse(!is.na(irr_m), "none", NA_character_)),
		irrigation_source = carobiner::replace_values(
			tolower(trimws(as.character(r10$e11))),
			c("ground water", "deep well", "shallow well", "pond diversion", "river diversion", "water cans", "other"),
			c("groundwater", "groundwater", "groundwater", "pond", "river", "unknown", "unknown"),
			must_have = FALSE
		),
		soil_texture = carobiner::replace_values(tolower(trimws(as.character(r10$e13))), c("sand/loam", "other"), c("sandy loam", NA), must_have = FALSE),
		soil_color = tolower(trimws(as.character(r10$e15))),
		landscape_position = tolower(trimws(as.character(r10$e16)))
	)
	d3 <- d3[!duplicated(paste(d3$hhid, d3$field_id)), ]

	# Plot-level land prep and organic matter (Section F)
	om_fym <- to_kg(r12$f9a, r12$f9b)
	om_oth <- to_kg(r12$f12b, r12$f12c)
	has_fym <- !is.na(r12$f9a) & r12$f9a > 0
	oth_t <- carobiner::replace_values(
		trimws(as.character(r12$f12a)),
		c("Mulch/compost", "None", "Crop residue from this farm", "Crop residue from other farms",
		  "A combination of organic inputs", "Household refuse", "Other"),
		c("compost", "none", "crop residue", "crop residue", "unknown", "unknown", "unknown"),
		must_have = FALSE
	)
	has_oth <- !is.na(oth_t) & oth_t != "none"
	om_type <- ifelse(has_fym & has_oth, paste("farmyard manure", oth_t, sep = ";"),
	           ifelse(has_fym, "farmyard manure",
	           ifelse(has_oth, oth_t,
	           ifelse(!is.na(r12$f9a) & r12$f9a == 0 & oth_t == "none", "none", NA_character_))))
	om_kg <- ifelse(is.na(om_fym) & is.na(om_oth), NA_real_, rowSums(cbind(om_fym, om_oth), na.rm = TRUE))
	lp <- carobiner::replace_values(
		trimws(as.character(r12$f6a)),
		c("Zero/minimum tillage", "Hand hoe", "Animal, mouldboard plough", "Other", "Mixed method", "Planting pits", "Ridge tillage"),
		c("minimum tillage", "hoeing", "ploughing", "unknown", "unknown", "basins", "ridge tillage"),
		must_have = FALSE
	)
	d4 <- data.frame(
		hhid = as.character(r12$hhid),
		field_id = as.character(r12$f2a),
		land_prep_method = lp,
		OM_used = ifelse(is.na(om_type), NA, om_type != "none"),
		OM_type = om_type,
		OM_kg = om_kg
	)
	d4 <- d4[!duplicated(paste(d4$hhid, d4$field_id)), ]

	# Crop area and harvest (Section G1)
	d5 <- data.frame(
		hhid = as.character(r14$hhid),
		season = as.character(r14$g1_1),
		field_id = as.character(r14$g1_2),
		crop = tolower(trimws(as.character(r14$g1_4))),
		field_size = to_ha(r14$g1_6a, r14$g1_6b),
		harv_kg = to_kg(r14$g1_7a, r14$g1_7b)
	)
	d5$field_size[!is.na(d5$field_size) & d5$field_size < 0.0001] <- NA
	d5 <- d5[!is.na(d5$crop) & !is.na(d5$field_size), ]
	d5 <- aggregate(cbind(field_size, harv_kg) ~ hhid + season + field_id + crop, data = d5,
		FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = stats::na.pass)

	# Seed and fertilizer inputs (Section G2)
	s_u <- ifelse(!is.na(r16$g2_5b), as.character(r16$g2_5b),
	       ifelse(!is.na(r16$g2_6b), as.character(r16$g2_6b),
	       ifelse(!is.na(r16$g2_7b), as.character(r16$g2_7b), as.character(r16$g2_8b))))
	s_qty <- rowSums(r16[, c("g2_5a", "g2_6a", "g2_7a", "g2_8a")], na.rm = TRUE)
	s_kg <- to_kg(s_qty, s_u)
	s_kg[!is.na(s_kg) & s_kg <= 0] <- NA
	s_val <- rowSums(r16[, c("g2_5c", "g2_7c", "g2_8c")], na.rm = TRUE)
	f_kg <- to_kg(r16$g2_13a, r16$g2_13b)
	ft <- carobiner::replace_values(
		trimws(as.character(r16$g2_11)),
		c("D. Compound", "S. Compound", "Urea", "Super D", "Other", "A combination", "None"),
		c("D-compound", "S-compound", "urea", "DSP", "unknown", "unknown", "none"),
		must_have = FALSE
	)
	d6 <- data.frame(
		hhid = as.character(r16$hhid),
		season = as.character(r16$g2_1),
		field_id = as.character(r16$g2_2),
		crop = tolower(trimws(as.character(r16$g2_4))),
		seed_kg = s_kg,
		seed_price = ifelse(!is.na(s_kg) & s_kg > 0 & s_val > 0, s_val / s_kg, NA_real_),
		fertilizer_type = ft,
		fert_kg = f_kg,
		fertilizer_price = ifelse(!is.na(f_kg) & f_kg > 0 & !is.na(r16$g2_13c) & r16$g2_13c > 0, as.numeric(r16$g2_13c) / f_kg, NA_real_)
	)
	d6 <- d6[!duplicated(paste(d6$hhid, d6$season, d6$field_id, d6$crop)), ]

	# Variety and seed source (Section G4)
	d7 <- data.frame(
		hhid = as.character(r20$hhid),
		crop = tolower(trimws(as.character(r20$g4_2))),
		seed_source = trimws(as.character(r20$g4_6)),
		variety = ifelse(!is.na(r20$g4_10a), as.character(r20$g4_10a),
		          ifelse(!is.na(r20$g4_10b), as.character(r20$g4_10b), as.character(r20$g4_10c)))
	)
	d7 <- d7[!duplicated(paste(d7$hhid, d7$crop)), ]

	# Residue and sales (Section H)
	u_sale_kg <- to_kg(rep(1, nrow(r22)), r22$h15b)
	d8 <- data.frame(
		hhid = as.character(r22$hhid),
		season = as.character(r22$h1),
		crop = tolower(trimws(as.character(r22$h2))),
		res_kg = to_kg(r22$h6a, r22$h6b),
		prev_res_kg = to_kg(r22$h8a, r22$h8b),
		sold_kg = to_kg(r22$h15a, r22$h15b),
		crop_price = ifelse(!is.na(r22$h16) & r22$h16 > 0 & !is.na(u_sale_kg) & u_sale_kg > 0, as.numeric(r22$h16) / u_sale_kg, NA_real_),
		market_type = trimws(as.character(r22$h17))
	)
	d8 <- d8[!duplicated(paste(d8$hhid, d8$season, d8$crop)), ]

	# Merge plot x crop tables, then parcel, then household
	d <- merge(d5, d6, by = c("hhid", "season", "field_id", "crop"), all.x = TRUE)
	d <- merge(d, d4, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d3, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d7, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d8, by = c("hhid", "season", "crop"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid")
	d <- merge(d, d2, by = "hhid", all.x = TRUE)

	# Normalize plot totals to per-ha rates
	ok_a <- !is.na(d$field_size) & d$field_size > 0
	d$yield <- ifelse(ok_a, d$harv_kg / d$field_size, NA_real_)
	d$seed_rate <- ifelse(ok_a, d$seed_kg / d$field_size, NA_real_)
	d$fertilizer_amount <- ifelse(ok_a, d$fert_kg / d$field_size, NA_real_)
	d$OM_amount <- ifelse(ok_a, d$OM_kg / d$field_size, NA_real_)
	d$fwy_residue <- ifelse(ok_a, d$res_kg / d$field_size, NA_real_)
	d$residue_prevcrop <- ifelse(ok_a, d$prev_res_kg / d$field_size, NA_real_)
	d$yield_marketable <- ifelse(ok_a, d$sold_kg / d$field_size, NA_real_)
	d$N_fertilizer <- ifelse(d$fertilizer_type == "urea", d$fertilizer_amount * 0.46, ifelse(d$fertilizer_type == "none", 0, NA_real_))
	d$P_fertilizer <- ifelse(d$fertilizer_type %in% c("urea", "none"), 0, NA_real_)
	d$K_fertilizer <- ifelse(d$fertilizer_type %in% c("urea", "none"), 0, NA_real_)
	d$harv_kg <- d$seed_kg <- d$fert_kg <- d$OM_kg <- d$res_kg <- d$prev_res_kg <- d$sold_kg <- NULL

	# Standardize crop and season names
	d$crop <- carobiner::replace_values(
		d$crop,
		c("amaranthus", "bambara nuts", "bean", "chick-peas", "cow-peas", "cow-peas,", "irish potato",
		  "other crops", "other grains", "other perennial", "other pulses", "other pulses, nuts",
		  "other roots, tubers", "nuts", "other vegetables", "red pepper",
		  "peas", "pigeonpea", "sugar cane", "sweet potato", "tomatoes", "unknown, nuts", "other crops, nuts"),
		c("amaranth", "bambara groundnut", "common bean", "chickpea", "cowpea", "cowpea", "potato",
		  "unknown", "cereal", "unknown", "pulse", "pulse",
		  "root", "groundnut", "vegetable", "chili pepper",
		  "pea", "pigeon pea", "sugarcane", "sweetpotato", "tomato", "groundnut", "groundnut"),
		must_have = FALSE
	)
	d$season <- ifelse(grepl("Rainy", d$season), "wet", ifelse(grepl("Dry", d$season), "dry", NA_character_))

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "rice", "millet", "finger millet", "pearl millet", "wheat")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "groundnut", "soybean", "cowpea", "pigeon pea", "chickpea", "bambara groundnut", "pea", "sunflower", "sesame", "pulse")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop %in% c("tomato", "pumpkin", "banana", "mango", "papaya", "avocado", "orange", "pepper", "okra")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "vegetable", "tobacco", "tea")] <- "leaves"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop == "cotton"] <- "lint"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$country <- "Malawi"
	d$currency <- "MWK"
	d$survey_year <- 2013L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- TRUE
	d$yield_isfresh <- TRUE

	d <- unique(d)
	d$trial_id <- paste(d$location, d$hhid, seq_len(nrow(d)), sep = "-")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
