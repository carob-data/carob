# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# residue_left: crop residue of this crop that was left on the field and not burned (kg/ha)

carob_script <- function(path) {

"
Ghana Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Baseline Evaluation Survey

As part of the US government's Feed the Future initiative that aims to address global hunger and food security issues in sub-Saharan Africa, the US Agency for International Development is supporting three multi-stakeholder agricultural research projects under Africa Research In Sustainable Intensification for the Next Generation (Africa RISING - AR) program. The overall aim of the program is to transform agricultural systems through sustainable intensification projects in Ghana, Ethiopia, Tanzania, Malawi, Mali, and (potentially) Zambia. In West Africa, IITA works with multi-disciplinary R4D partners in selected communities located in Northern Ghana and Southern Mali. More particularly, in Northern Ghana three regions were chosen for the study: the Northern, Upper-East and Upper-West regions. These areas cover both maize-based and rice-vegetables-based systems and therefore allow to address the production constraints characterizing both realities. As IFPRI (2012) highlights, the northern regions of Ghana are characterized by small land holdings and low input - low output farming systems, which adversely impact food security.
"

issues <- "
	Some plots have small reported areas paired with large harvests or fertilizer inputs, producing high per-ha rates; kept as reported.
	Manure and fertilizer entries recorded in non-weight local units (e.g. donkey carts, bowls, buckets) lack kg conversion factors and are left NA.
	The amounts of fertilizer and organic matter are reported for the plot and not for the crop. For plots with more than one crop record, fertilizer_amount and OM_amount are the plot total divided by the area of the plot, that is the average rate over the whole plot. The area of the plot is computed from the area of each crop and the percentage of the plot it covers; if that percentage is missing they are NA. The old version of this script divided the plot total by the area of each crop.
	The amount of crop residue left on the field was stored in residue_prevcrop by the old version of this script. That variable is for the residue of the previous crop; the amount is now in the new variable residue_left.
	The cost of manure (f8) and of other organic inputs (f13d) is a price per unit, not a total. OM_price is now the price of manure per unit divided by the weight of the unit; the old version divided the unit price by the total amount.
"

notes <- "
	Only household head demographics, parcel, plot management, crop production, seed, and sales modules are processed.
	Community and district coordinates in Northern, Upper East, and Upper West Ghana were added by the first contributor; their source was not recorded (geo_from_source = FALSE). Some communities have no coordinates.
	survey_year (2014) is from the metadata of the dataset (collected from May to July 2014); planting_date is set to 2013, the season before the survey, and was not checked.
	Non-crop land uses (fallow, planted/natural trees, other uses) are excluded from crop rows.
	Not processed: 001_HHvisit.dta, 002_Interview.dta, 004_Section C-005_Section D, 010_Section G3-011_Section G4, 013_Section I-030_Filter, and 031_Section CA-045_Section CH2 (community modules).
"

	uri <- "doi:10.7910/DVN/QUB9UT"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=7,
		data_organization = "IFPRI",
		publication = NA,
		project = "Africa RISING",
		carob_date = "2026-04-04",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 70
	)

	f3 <- ff[basename(ff) == "003_Section B.dta"]
	f6 <- ff[basename(ff) == "006_Section E.dta"]
	f7 <- ff[basename(ff) == "007_Section F.dta"]
	f8 <- ff[basename(ff) == "008_Section G1.dta"]
	f9 <- ff[basename(ff) == "009_Section G2.dta"]
	f12 <- ff[basename(ff) == "012_Section H.dta"]

	r3 <- carobiner::read.dta(f3)
	r6 <- carobiner::read.dta(f6)
	r7 <- carobiner::read.dta(f7)
	r8 <- carobiner::read.dta(f8)
	r9 <- carobiner::read.dta(f9)
	r12 <- carobiner::read.dta(f12)

	# Helper to convert metric/bag units to kg; unconvertible local units -> NA
	unit_kg <- function(qty, u) {
		q <- as.numeric(qty)
		q[!is.na(q) & q < 0] <- NA_real_
		u <- tolower(trimws(as.character(u)))
		w <- ifelse(grepl("^kilogram|^kg$", u), 1,
			ifelse(grepl("^gram", u), 0.001,
			ifelse(grepl("120", u), 120,
			ifelse(grepl("100", u), 100,
			ifelse(grepl("50", u), 50,
			ifelse(grepl("25", u), 25,
			ifelse(grepl("^ton", u), 1000, NA_real_)))))))
		ifelse(!is.na(q) & !is.na(w), q * w, NA_real_)
	}
	clean_crop <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x <- carobiner::replace_values(x,
			c("ayoyo", "bambara nuts", "bean", "garden eggs", "irish potato",
			  "other cereals", "pigeonpea", "red pepper", "green pepper", "tomatoes",
			  "sweet potato", "other vegetable", "other pulses, nuts", "other roots, tubers",
			  "other crops", "bitter leaves", "pasture/grazing"),
			c("jute mallow", "bambara groundnut", "common bean", "african eggplant", "potato",
			  "cereal", "pigeon pea", "pepper", "pepper", "tomato",
			  "sweetpotato", "vegetable", "pulse", "root",
			  "unknown", "bitter leaf", "pasture"),
			must_have = FALSE
		)
		x[x %in% c("", "fallow", "planted trees", "natural trees", "other uses")] <- NA_character_
		x
	}
	sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)

	# Household head demographics and household size (Section B)
	hh_n <- aggregate(b3 ~ hhid, data = r3, FUN = length)
	names(hh_n) <- c("hhid", "hh_size")
	hh_n$hhid <- as.character(hh_n$hhid)

	r3_h <- r3[!is.na(r3$b2) & trimws(as.character(r3$b2)) == "Head", ]
	r3_h <- r3_h[!duplicated(r3_h$hhid), ]
	d2 <- data.frame(
		hhid = as.character(r3_h$hhid),
		adm1 = trimws(as.character(r3_h$a1)),
		adm2 = trimws(as.character(r3_h$a2)),
		location = trimws(as.character(r3_h$a3)),
		sex = tolower(trimws(as.character(r3_h$b3))),
		is_head = TRUE,
		age = as.numeric(r3_h$b4a),
		civil_status = tolower(trimws(as.character(r3_h$b6))),
		education = tolower(trimws(as.character(r3_h$b7)))
	)
	d2$age[!is.na(d2$age) & d2$age < 12] <- NA_real_
	d2 <- merge(d2, hh_n, by = "hhid", all = TRUE)

	# Parcel characteristics (Section E; fix inverted irrigated logic and standardize irrigation_source)
	p_ha <- as.numeric(r6$e3a_HA)
	p_ha[!is.na(p_ha) & p_ha <= 0] <- NA_real_
	fl_tot <- aggregate(farmland ~ hhid, data = data.frame(hhid = as.character(r6$hhid), farmland = p_ha), FUN = sum_na, na.action = na.pass)

	e9 <- trimws(as.character(r6$e9))
	e10 <- trimws(as.character(r6$e10))
	irrig <- ifelse(is.na(e9) | e9 == "", NA, grepl("irrigation", e9, ignore.case = TRUE))
	isrc <- carobiner::replace_values(e10,
		c("Ground water", "Deep well", "Shallow well", "River diversion", "Pond diversion",
		  "Water harvesting", "Water cans", "Drip irrigation", "Other"),
		c("groundwater", "groundwater", "groundwater", "river", "pond",
		  "harvested rainwater", NA_character_, NA_character_, "unknown"),
		must_have = FALSE
	)
	isrc[is.na(isrc) & grepl("Groundwater", e9)] <- "groundwater"
	isrc[is.na(isrc) & grepl("Surface", e9)] <- "surface water"
	isrc[is.na(isrc) & !is.na(irrig) & !irrig] <- "none"
	imeth <- ifelse(e10 == "Drip irrigation", "drip",
		ifelse(e10 == "Water cans", "manual",
		ifelse(grepl("Surface", e9), "surface",
		ifelse(!is.na(irrig) & !irrig, "none",
		ifelse(!is.na(irrig) & irrig, "unknown", NA_character_)))))

	d3 <- data.frame(
		hhid = as.character(r6$hhid),
		field_id = as.character(r6$parcid),
		irrigated = irrig,
		irrigation_method = imeth,
		irrigation_source = isrc,
		soil_texture = carobiner::replace_values(tolower(trimws(as.character(r6$e12))),
			c("sand/loam", "other"), c("sandy loam", "unknown"), must_have = FALSE),
		soil_color = tolower(trimws(as.character(r6$e14))),
		land_form = tolower(gsub("Gentile", "Gentle", trimws(as.character(r6$e15))))
	)
	d3 <- d3[!duplicated(d3[, c("hhid", "field_id")]), ]

	# Plot management, fertilizer, and organic inputs (Section F; do NOT sum f11a qty + f11c value!)
	f5 <- trimws(as.character(r7$f5a))
	lp_method <- carobiner::replace_values(tolower(f5),
		c("hand hoe", "tractor, disc plough", "tractor, mouldboard plough",
		  "animal, disc plough", "animal, mouldboard plough", "zero/minimum tillage",
		  "ridge tillage", "tied ridge tillage", "planting pits", "ripping",
		  "strip/zonal tillage", "mixed method", "other"),
		c("hoeing", "ploughing", "ploughing",
		  "ploughing", "ploughing", "minimum tillage",
		  "ridge tillage", "tied ridges", "basins", "ripping",
		  "strip tillage", "unknown", "unknown"),
		must_have = FALSE
	)
	lp_impl <- ifelse(grepl("disc plough", tolower(f5)), "disc plough",
		ifelse(grepl("mouldboard plough", tolower(f5)), "mouldboard plough",
		ifelse(tolower(f5) == "hand hoe", "hoe",
		ifelse(tolower(f5) == "ripping", "ripper", NA_character_))))
	lp_trac <- ifelse(grepl("^animal", tolower(f5)), "animal",
		ifelse(grepl("^tractor", tolower(f5)), "tractor",
		ifelse(tolower(f5) == "hand hoe", "manual", NA_character_)))

	ft <- carobiner::replace_values(trimws(as.character(r7$f10a)),
		c("S. Compound", "Urea", "Super D", "A combination", "Other", "SA", "D. Compound", "None"),
		c("S-compound", "urea", "DSP", "unknown", "unknown", "DAS", "D-compound", "none"),
		must_have = FALSE
	)
	fert_kg <- unit_kg(r7$f11a, r7$f11b)
	fert_val <- as.numeric(r7$f11c)
	fert_val[!is.na(fert_val) & fert_val < 0] <- NA_real_

	om1 <- unit_kg(r7$f7a, r7$f7b)
	om2 <- unit_kg(r7$f13a, r7$f13b)
	om_kg <- ifelse(is.na(om1) & is.na(om2), NA_real_, rowSums(cbind(om1, om2), na.rm = TRUE))
	om_v1 <- as.numeric(r7$f8); om_v1[!is.na(om_v1) & om_v1 < 0] <- NA_real_
	# f8 is the price of manure per unit of f7b
	om_val <- om_v1 / unit_kg(rep(1, nrow(r7)), r7$f7b)

	om_t2 <- carobiner::replace_values(trimws(as.character(r7$f12)),
		c("None", "Mulch/compost", "Crop residue from this farm", "Crop residue from other farms", "Household waste", "A combination of organic inputs", "Other"),
		c("none", "compost", "crop residue", "crop residue", "unknown", "unknown", "unknown"),
		must_have = FALSE
	)
	has_man <- !is.na(r7$f7a) & as.numeric(r7$f7a) > 0
	om_type <- ifelse(has_man & !is.na(om_t2) & om_t2 != "none", paste("farmyard manure", om_t2, sep = ";"),
		ifelse(has_man, "farmyard manure", om_t2))

	d4 <- data.frame(
		hhid = as.character(r7$hhid),
		field_id = as.character(r7$parcid),
		plot_id = as.character(r7$plotid),
		land_prep_method = lp_method,
		land_prep_implement = lp_impl,
		land_prep_traction = lp_trac,
		fertilizer_type = ft,
		fert_kg = fert_kg,
		fert_val = fert_val,
		OM_type = om_type,
		om_kg = om_kg,
		om_val = om_val
	)
	d4 <- d4[!duplicated(d4[, c("hhid", "field_id", "plot_id")]), ]

	# Crop harvest by plot (Section G1)
	g1_ha <- as.numeric(r8$g1_4a_HA)
	g1_ha[!is.na(g1_ha) & g1_ha <= 0] <- NA_real_
	g1_kg <- as.numeric(r8$g1_6a_KG)
	g1_kg[!is.na(g1_kg) & g1_kg < 0] <- NA_real_
	d5 <- data.frame(
		hhid = as.character(r8$hhid),
		field_id = as.character(r8$parcid),
		plot_id = as.character(r8$plotid),
		crop = clean_crop(r8$cropid),
		field_size = g1_ha,
		harv_kg = g1_kg
	)
	d5 <- d5[!is.na(d5$crop), ]
	d5 <- aggregate(cbind(field_size, harv_kg) ~ hhid + field_id + plot_id + crop, data = d5, FUN = sum_na, na.action = na.pass)
	# percentage of the plot planted with the crop
	pc <- data.frame(
		hhid = as.character(r8$hhid),
		field_id = as.character(r8$parcid),
		plot_id = as.character(r8$plotid),
		crop = clean_crop(r8$cropid),
		pct = as.numeric(r8$g1_5)
	)
	pc <- pc[!duplicated(pc[, c("hhid", "field_id", "plot_id", "crop")]), ]
	d5 <- merge(d5, pc, by = c("hhid", "field_id", "plot_id", "crop"), all.x = TRUE)

	# Seed rates by plot x crop (Section G2)
	smat <- cbind(as.numeric(r9$g2_2a_KG), as.numeric(r9$g2_3a_KG), as.numeric(r9$g2_4a_KG), as.numeric(r9$g2_5a_KG))
	smat[!is.na(smat) & smat < 0] <- NA_real_
	seed_kg <- ifelse(rowSums(!is.na(smat)) == 0, NA_real_, rowSums(smat, na.rm = TRUE))
	d6 <- data.frame(
		hhid = as.character(r9$hhid),
		field_id = as.character(r9$parcid),
		plot_id = as.character(r9$plotid),
		crop = clean_crop(r9$cropid),
		seed_kg = seed_kg
	)
	d6 <- d6[!is.na(d6$crop), ]
	d6 <- aggregate(seed_kg ~ hhid + field_id + plot_id + crop, data = d6, FUN = sum_na, na.action = na.pass)

	# Crop sales, residue, and price per kg (Section H; h13_KG is already GHS/kg!)
	clean_pos <- function(x) { v <- as.numeric(x); v[!is.na(v) & v < 0] <- NA_real_; v }
	pr_kg <- clean_pos(r12$h13_KG)
	pr_kg[!is.na(pr_kg) & pr_kg <= 0] <- NA_real_
	d7 <- data.frame(
		hhid = as.character(r12$hhid),
		field_id = as.character(r12$parcid),
		plot_id = as.character(r12$plotid),
		crop = clean_crop(r12$cropid),
		res_kg = clean_pos(r12$h5a_KG),
		prev_res_kg = clean_pos(r12$h7a_KG),
		sold_kg = clean_pos(r12$h12a_KG),
		crop_price = pr_kg
	)
	d7 <- d7[!is.na(d7$crop), ]
	d7 <- d7[!duplicated(d7[, c("hhid", "field_id", "plot_id", "crop")]), ]

	# Merge all tables onto plot x crop records
	d <- merge(d5, d4, by = c("hhid", "field_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d6, by = c("hhid", "field_id", "plot_id", "crop"), all.x = TRUE)
	d <- merge(d, d7, by = c("hhid", "field_id", "plot_id", "crop"), all.x = TRUE)
	d <- merge(d, d3, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, fl_tot, by = "hhid", all.x = TRUE)

	# fertilizer and organic matter are reported for the plot; if the plot has more than one crop record, they are divided by the area of the plot
	k <- paste(d$hhid, d$field_id, d$plot_id)
	shared <- k %in% k[duplicated(k)]
	# plot area = area of the crop / fraction of the plot with the crop; the largest value of the crops on the plot
	plot_ha <- d$field_size / (d$pct / 100)
	plot_ha[which(d$pct <= 0 | d$pct > 100)] <- NA
	plot_ha[is.na(plot_ha)] <- -1
	plot_ha <- as.vector(tapply(plot_ha, k, function(v) if (any(v < 0)) NA else max(v))[k])
	# area to divide the inputs of the plot by
	input_ha <- ifelse(shared, plot_ha, d$field_size)
	ok_a <- !is.na(d$field_size) & d$field_size > 0
	d$yield <- ifelse(ok_a & !is.na(d$harv_kg), d$harv_kg / d$field_size, NA_real_)
	d$crop_amount_sold <- d$sold_kg
	d$yield_marketable <- ifelse(ok_a & !is.na(d$sold_kg), d$sold_kg / d$field_size, NA_real_)
	d$fwy_residue <- ifelse(ok_a & !is.na(d$res_kg), d$res_kg / d$field_size, NA_real_)
	d$residue_left <- ifelse(ok_a & !is.na(d$prev_res_kg), d$prev_res_kg / d$field_size, NA_real_)
	d$seed_rate <- ifelse(ok_a & !is.na(d$seed_kg), d$seed_kg / d$field_size, NA_real_)
	d$fertilizer_amount <- ifelse(ok_a & !is.na(d$fert_kg), d$fert_kg / input_ha, NA_real_)
	# N is only known for urea and ammonium sulfate (SA); the other types are compounds without a grade or combinations
	Ncontent <- c(urea = 0.46, DAS = 0.21, none = 0)
	d$N_fertilizer <- d$fertilizer_amount * Ncontent[d$fertilizer_type]
	d$N_fertilizer[which(d$fertilizer_type == "none")] <- 0
	d$P_fertilizer <- d$K_fertilizer <- ifelse(is.na(d$N_fertilizer), NA, 0)
	d$fertilizer_price <- ifelse(!is.na(d$fert_val) & !is.na(d$fert_kg) & d$fert_kg > 0, d$fert_val / d$fert_kg, NA_real_)
	d$OM_amount <- ifelse(ok_a & !is.na(d$om_kg), d$om_kg / input_ha, NA_real_)
	d$OM_price <- d$om_val
	d$harv_kg <- d$sold_kg <- d$res_kg <- d$prev_res_kg <- d$seed_kg <- NULL
	d$fert_kg <- d$fert_val <- d$om_kg <- d$om_val <- d$pct <- NULL

	# Community and district coordinates in Northern, Upper East, and Upper West Ghana (fixing Gia & Shia)
	geo <- data.frame(
		location = c("Nyagli", "Pase", "Tanina", "Goripie", "Fian", "Goli", "Goriyiri", "Gyilli", "Issa", "Naro",
			"Papu", "Sa Gie", "Tabiase", "Wogu", "Cheyohi No. 2", "Gbanjon", "Tingoli", "Disiga", "Duko", "Gushie",
			"Jana", "Kadia", "Kukobila", "Nabogu", "Pigu", "Tibali", "Tindan", "Arigu", "Kukua", "Nasia",
			"Gia", "Nyangua", "Shia"),
		longitude = c(-2.4004, -2.7110, -2.4820, -2.2710, -2.4670, -2.6330, -2.6190, -2.6310, -2.3347, -2.4620,
			-2.5790, -2.3500, -2.3410, -2.3860, -0.9840, -1.1020, -1.0458, -0.8065, -0.9486, -0.8600,
			-0.8060, -0.8567, -0.8062, -0.8220, -0.8272, -0.8760, -0.9034, -0.8756, -0.8182, -0.8033,
			-1.1160, -1.1067, -0.7760),
		latitude = c(10.1306, 10.0379, 9.8060, 9.9730, 10.3880, 10.2950, 10.3250, 10.2013, 10.3890, 10.3260,
			10.2350, 10.2590, 10.3860, 10.4250, 9.4420, 9.4510, 9.3340, 10.1240, 9.5600, 9.8080,
			9.4781, 9.9060, 10.1239, 9.7473, 9.9762, 9.6633, 9.6690, 10.5760, 10.3048, 10.1608,
			10.8800, 10.8806, 10.6760)
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)
	geo1 <- data.frame(
		adm2 = c("West Maprusi", "Kassena Nankana East", "Salvelugu", "Wa West", "Wa East", "Tolon/Kumbungu", "Nadowli", "Bongo", "Talensi-Nabdam"),
		lon = c(-0.8530, -1.1251, -0.8240, -2.6395, -2.0900, -1.0660, -2.6630, -0.8070, -0.7655),
		lat = c(10.4143, 10.6659, 9.6163, 10.0060, 10.1662, 9.4330, 10.3668, 10.9090, 10.7039)
	)
	d <- merge(d, geo1, by = "adm2", all.x = TRUE)
	d$longitude[is.na(d$longitude)] <- d$lon[is.na(d$longitude)]
	d$latitude[is.na(d$latitude)] <- d$lat[is.na(d$latitude)]
	d$lat <- d$lon <- NULL

	d$adm1 <- carobiner::replace_values(d$adm1,
		c("Northern Region", "Upper East region", "Upper West region"),
		c("Northern", "Upper East", "Upper West"),
		must_have = FALSE
	)
	d$adm2 <- carobiner::replace_values(d$adm2,
		c("Salvelugu", "West Maprusi"),
		c("Savelugu", "West Mamprusi"),
		must_have = FALSE
	)

	# Assign yield_part by crop
	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "rice", "sorghum", "pearl millet", "finger millet", "millet", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("groundnut", "common bean", "soybean", "bambara groundnut", "cowpea", "pigeon pea", "pulse", "shea nut", "sesame")] <- "seed"
	d$yield_part[d$crop %in% c("yam", "potato", "tiger nut")] <- "tubers"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato", "root")] <- "roots"
	d$yield_part[d$crop == "onion"] <- "bulbs"
	d$yield_part[d$crop %in% c("pepper", "okra", "tomato", "african eggplant", "watermelon", "mango", "oil palm", "cotton")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "jute mallow", "bitter leaf", "tobacco", "vegetable")] <- "leaves"
	d$yield_part[d$crop == "pasture"] <- "aboveground biomass"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$country <- "Ghana"
	d$currency <- "GHS"
	d$survey_year <- 2014L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$geo_source <- "community and district coordinates added by the first contributor; source not recorded"
	d$yield_isfresh <- ifelse(!is.na(d$yield), TRUE, NA)
	d$plot_id <- paste(d$field_id, d$plot_id, sep = "-")
	d$field_id <- NULL
	d$trial_id <- "1"
	d$planting_date <- "2013"

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
