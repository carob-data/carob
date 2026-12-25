# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# residue_left: crop residue of this crop that was left on the field and not burned (kg/ha)

carob_script <- function(path) {

"
Mali Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Baseline Evaluation Survey

As part of the US government's Feed the Future initiative that aims to address global hunger and food security issues in sub-Saharan Africa, the US Agency for International Development is supporting three multi-stakeholder agricultural research projects under Africa Research In Sustainable Intensification for the Next Generation (Africa RISING - AR) program. The overall aim of the program is to transform agricultural systems through sustainable intensification projects in Ghana, Ethiopia, Tanzania, Malawi, Mali, and (potentially) Zambia. In West Africa, IITA works with multi-disciplinary R4D partners in selected communities located in Northern Ghana and Southern Mali. More particularly, in Southern Mali the AR-WA project focuses on sorghum-millet-legume-vegetable-livestock systems in the Bougouni, Yanfolila and Koutiala districts, which are situated in the Sikasso region. The Africa RISING partners in Mali include several international institutions: the International Crops Research Institute for the Semi-Arid Tropics (ICRISAT), the International Livestock Research Institute (ILRI), the Asian Vegetable Research and Development Center (AVRDC), the International Center for Research in Agroforestry or World Agroforestry Center (ICRAF); as well as local partners: L'Association Malienne d'Eveil et de Développement Durable (AMEDD), L'Association Malienne pour la Sécurité et la Souveraineté Alimentaires (AMASSA), Mouvement Biologique du Mali (MOBIOM).
"

issues <- "
	Plots labeled 'M2' with tiny areas (<0.01 ha) and large harvests (>50 kg) likely reflect hectares mislabeled as m2; field_size and per-ha rates set NA.
	Crop areas of less than 1 m2 (44 records, with yields up to 5000 t/ha) were also set to NA. Some remaining plots have small areas paired with large harvests, producing high per-ha yields; kept as reported.
	Storage (dmy_storage) is reported for the household and crop and is only given if the household grew the crop on one plot; the old version of this script divided the household total by the area of each plot.
	The date of the interview is not used. survey_year (2014) is from the metadata of the dataset (collected in May and June 2014); planting_date is set to 2013, the season before the survey, and was not checked.
	Local manure units without documented kg conversion weights (primarily donkey carts and basins) are left NA for OM_amount.
	The amounts of fertilizer and organic matter are reported for the plot and not for the crop. For plots with more than one crop record, fertilizer_amount and OM_amount are the plot total divided by the area of the plot, that is the average rate over the whole plot. The area of the plot is computed from the area of each crop and the percentage of the plot it covers; if that percentage is missing they are NA. The old version of this script divided the plot total by the area of each crop.
	The amount of crop residue left on the field was stored in residue_prevcrop by the old version of this script. That variable is for the residue of the previous crop; the amount is now in the new variable residue_left.
	The cost of manure (f8) and of other organic inputs (f13d) is a price per unit, not a total. OM_price is now the price of manure per unit divided by the weight of the unit; the old version divided the unit price by the total amount.
"

notes <- "
	Only household interview, head demographics, parcel, plot management, crop harvest/seed/variety/sales, and community GPS modules are processed.
	Area columns e3a_HA and g1_4a_HA are already expressed in hectares; crop harvest, seed, and sales use the dataset's *_conv kg factors.
	Soil texture 'clay and rocky soil' mapped to 'clay' and 'rocky soil' to 'coarse'.
	Erroneous GPS coordinates for six communities (Tiere, Zansoni, Konseguela, M'Pessoba, N'golonianasso, Bobola-Zangasso) were replaced by the first contributor; the source of the new coordinates was not recorded (geo_from_source = FALSE).
	Not processed: 002_HHvisit.dta, 004_Section C-005_Section D, 010_Section G3 (labor), 014_Section J1-030_Filter (livestock, assets, income, consumption, shocks), and 033_Section CB-047_Section CH2 (community modules).
"

	uri <- "doi:10.7910/DVN/UDKSBJ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=6,
		data_organization = "IFPRI",
		publication = NA,
		project = "Africa RISING",
		carob_date = "2026-02-20",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "001_Interview.dta"]
	f3 <- ff[basename(ff) == "003_Section B.dta"]
	f6 <- ff[basename(ff) == "006_Section E.dta"]
	f7 <- ff[basename(ff) == "007_Section F.dta"]
	f8 <- ff[basename(ff) == "008_Section G1.dta"]
	f9 <- ff[basename(ff) == "009_Section G2.dta"]
	f11 <- ff[basename(ff) == "011_Section G4.dta"]
	f12 <- ff[basename(ff) == "012_Section H.dta"]
	f13 <- ff[basename(ff) == "013_Section I.dta"]
	f31 <- ff[basename(ff) == "031_Coordinates.dta"]
	f32 <- ff[basename(ff) == "032_Section CA.dta"]

	r1 <- carobiner::read.dta(f1)
	r3 <- carobiner::read.dta(f3)
	r6 <- carobiner::read.dta(f6)
	r7 <- carobiner::read.dta(f7)
	r8 <- carobiner::read.dta(f8)
	r9 <- carobiner::read.dta(f9)
	r11 <- carobiner::read.dta(f11)
	r12 <- carobiner::read.dta(f12)
	r13 <- carobiner::read.dta(f13)
	r31 <- carobiner::read.dta(f31)
	r32 <- carobiner::read.dta(f32)

	# Convert standard metric weight units (kg, bags, tons) to kg; local volume/cart units -> NA
	unit_kg <- function(qty, u) {
		q <- as.numeric(qty)
		q[!is.na(q) & q < 0] <- NA_real_
		u <- trimws(as.character(u))
		w <- ifelse(u == "Kilogram", 1,
			ifelse(u == "Gramme", 0.001,
			ifelse(u == "25 Kilo bag", 25,
			ifelse(u == "50 Kilo bag", 50,
			ifelse(u == "75 Kilo bag", 75,
			ifelse(u == "100 Kilo bag", 100,
			ifelse(u == "200 Kilo bag", 200,
			ifelse(u == "Tone", 1000, NA_real_))))))))
		ifelse(!is.na(q) & !is.na(w), q * w, NA_real_)
	}
	clean_crop <- function(x) {
		x <- trimws(tolower(as.character(x)))
		x[grepl("other", x)] <- "unknown"
		x <- carobiner::replace_values(x,
			c("african aubergine", "aubergine european", "garden eggs", "amaranthus",
			  "bambara nut", "bambara nuts", "nuts", "betterave/betterave sucre",
			  "bitter leaves", "carrots", "chick-peas", "coffe", "courge/courgette",
			  "cowpeas", "cow-peas", "echalotte", "green paper", "green pepper",
			  "red paper", "red pepper", "guinean sorrel", "iganme", "igname",
			  "irish potato", "palm tree", "pawpaw/papaya", "peas", "pigeonpeas",
			  "pigeonpea", "soyabean", "sugar cane", "sweet potato", "tomatoes", "bean",
			  "planted fodder", "pasture/grazing", "fallow", "natural trees", "planted trees", "tubers"),
			c("african eggplant", "eggplant", "african eggplant", "amaranth",
			  "bambara groundnut", "bambara groundnut", "bambara groundnut", "beetroot",
			  "bitter leaf", "carrot", "chickpea", "coffee", "zucchini",
			  "cowpea", "cowpea", "shallot", "pepper", "pepper",
			  "pepper", "pepper", "roselle", "yam", "yam",
			  "potato", "oil palm", "papaya", "pea", "pigeon pea",
			  "pigeon pea", "soybean", "sugarcane", "sweetpotato", "tomato", "common bean",
			  "forage crop", "pasture", NA_character_, NA_character_, NA_character_, "root"),
			must_have = FALSE
		)
		x[x == ""] <- NA_character_
		x
	}
	sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)

	# Household interview cover
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		adm2 = trimws(as.character(r1$a1)),
		adm3 = trimws(as.character(r1$a2)),
		location = trimws(as.character(r1$a3)),
		religion = tolower(trimws(as.character(r1$a18)))
	)
	d1 <- d1[!duplicated(d1$hhid), ]

	# Household head demographics and household size (Section B)
	hh_n <- aggregate(pid ~ hhid, data = r3, FUN = length)
	names(hh_n) <- c("hhid", "hh_size")
	hh_n$hhid <- as.character(hh_n$hhid)

	r3_h <- r3[!is.na(r3$b2) & trimws(as.character(r3$b2)) == "Head of Household", ]
	r3_h <- r3_h[!duplicated(r3_h$hhid), ]
	d2 <- data.frame(
		hhid = as.character(r3_h$hhid),
		sex = tolower(trimws(as.character(r3_h$b3))),
		is_head = TRUE,
		age = as.numeric(r3_h$b4a),
		civil_status = tolower(trimws(as.character(r3_h$b6))),
		education = tolower(trimws(as.character(r3_h$b7)))
	)
	d2$age[!is.na(d2$age) & d2$age < 12] <- NA_real_
	d2 <- merge(d2, hh_n, by = "hhid", all = TRUE)

	# Parcel characteristics (Section E; e3a_HA is already in ha)
	p_ha <- as.numeric(r6$e3a_HA)
	p_ha[!is.na(p_ha) & p_ha <= 0] <- NA_real_
	e4 <- as.character(r6$e4)
	fl_df <- data.frame(
		hhid = as.character(r6$hhid),
		farmland = p_ha,
		farmland_owned = ifelse(grepl("^Yes$", e4), p_ha, 0),
		communal_land = ifelse(grepl("communal$", e4), p_ha, 0),
		farmland_rentedin = ifelse(grepl("No, we rent", e4), p_ha, 0)
	)
	fl_tot <- aggregate(cbind(farmland, farmland_owned, communal_land, farmland_rentedin) ~ hhid,
		data = fl_df, FUN = sum_na, na.action = na.pass)

	e9 <- trimws(as.character(r6$e9))
	irrig <- ifelse(is.na(e9) | e9 == "", NA, e9 != "Rain")
	isrc <- carobiner::replace_values(e9,
		c("Rain", "Surface irrigation", "Groundwater irrigation", "A combination", "A combination (rain and irrigation)"),
		c("none", "surface water", "groundwater", "unknown", "unknown"),
		must_have = FALSE
	)
	imeth <- ifelse(is.na(e9) | e9 == "", NA_character_,
		ifelse(e9 == "Rain", "none",
		ifelse(e9 == "Surface irrigation", "surface", "unknown")))
	stex <- carobiner::replace_values(tolower(trimws(as.character(r6$e12))),
		c("sand/loam", "sand and clay", "rocky soil", "clay and rocky soil", "other", "don't know"),
		c("sandy loam", "sandy clay", "coarse", "clay", "unknown", "unknown"),
		must_have = FALSE
	)

	d3 <- data.frame(
		hhid = as.character(r6$hhid),
		field_id = as.character(r6$parcid),
		irrigated = irrig,
		irrigation_method = imeth,
		irrigation_source = isrc,
		soil_texture = stex,
		soil_color = tolower(trimws(as.character(r6$e14))),
		land_form = tolower(gsub("Gentile", "Gentle", trimws(as.character(r6$e15))))
	)
	d3 <- d3[!duplicated(d3[, c("hhid", "field_id")]), ]

	# Plot management and inputs (Section F)
	f5a <- trimws(as.character(r7$f5a))
	lp_method <- carobiner::replace_values(f5a,
		c("Animal, mouldboard plough", "Animal, disc plough", "Tractor, mouldboard plough", "Tractor, disc plough",
		  "Hand hoe", "Zero/minimum tillage", "Planting pits", "Ripping", "Strip/zonal tillage",
		  "Ridge tillage", "Tied Ridge tillage", "Mixed method", "Other"),
		c("ploughing", "ploughing", "ploughing", "ploughing",
		  "hoeing", "minimum tillage", "basins", "ripping", "strip tillage",
		  "ridge tillage", "tied ridges", "unknown", "unknown"),
		must_have = FALSE
	)
	lp_impl <- ifelse(grepl("disc plough", f5a), "disc plough",
		ifelse(grepl("mouldboard plough", f5a), "mouldboard plough",
		ifelse(f5a == "Hand hoe", "hoe",
		ifelse(f5a == "Ripping", "ripper", NA_character_))))
	lp_trac <- ifelse(grepl("^Animal", f5a), "animal",
		ifelse(grepl("^Tractor", f5a), "tractor",
		ifelse(f5a == "Hand hoe", "manual", NA_character_)))

	ft <- carobiner::replace_values(tolower(trimws(as.character(r7$f10a))),
		c("uree", "dap", "npk", "other", "cotton complex", "cereal complex", "a combination", "organic manure", "compost"),
		c("urea", "DAP", "NPK", "unknown", "unknown", "unknown", "unknown", NA_character_, NA_character_),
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
	om_type <- carobiner::replace_values(trimws(as.character(r7$f12)),
		c("A combination of organic inputs", "Other", "Crop residue from this farm",
		  "Household waste", "Mulch/compost", "None"),
		c("unknown", "unknown", "crop residue", "unknown", "compost", "none"),
		must_have = FALSE
	)

	d5 <- data.frame(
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
	d5 <- d5[!duplicated(d5[, c("hhid", "field_id", "plot_id")]), ]

	# Crop harvest by plot (Section G1; g1_4a_HA is already in ha)
	g1_ha <- as.numeric(r8$g1_4a_HA)
	g1_ha[!is.na(g1_ha) & g1_ha <= 0] <- NA_real_
	g1_harv <- as.numeric(r8$g1_6a) * as.numeric(r8$g1_6_conv)
	g1_harv[!is.na(g1_harv) & g1_harv < 0] <- NA_real_
	# Mislabeled M2 plots (<0.01 ha with >50 kg harvest -> impossible >5 t/ha on tiny garden beds)
	bad_m2 <- grepl("M2", as.character(r8$g1_4b)) & !is.na(g1_ha) & g1_ha < 0.01 & !is.na(g1_harv) & g1_harv > 50
	g1_ha[bad_m2] <- NA_real_
	# areas of less than 1 m2
	g1_ha[which(g1_ha < 0.0001)] <- NA_real_
	d6 <- data.frame(
		hhid = as.character(r8$hhid),
		field_id = as.character(r8$parcid),
		plot_id = as.character(r8$plotid),
		crop = clean_crop(r8$cropid),
		field_size = g1_ha,
		harv_kg = g1_harv,
		pct = as.numeric(r8$g1_5)
	)
	d6 <- d6[!is.na(d6$crop) & (is.na(d6$pct) | d6$pct != 0), ]
	d6 <- d6[!duplicated(d6[, c("hhid", "field_id", "plot_id", "crop")]), ]

	# Seed rates by plot x crop (Section G2; fix g2_4_conv typo)
	s1 <- as.numeric(r9$g2_2a) * as.numeric(r9$g2_2_conv)
	s2 <- as.numeric(r9$g2_3a) * as.numeric(r9$g2_3_conv)
	s3 <- as.numeric(r9$g2_4a) * as.numeric(r9$g2_4_conv)
	s4 <- as.numeric(r9$g2_5a) * as.numeric(r9$g2_5_conv)
	smat <- cbind(s1, s2, s3, s4)
	smat[!is.na(smat) & smat < 0] <- NA_real_
	seed_kg <- ifelse(rowSums(!is.na(smat)) == 0, NA_real_, rowSums(smat, na.rm = TRUE))
	d7 <- data.frame(
		hhid = as.character(r9$hhid),
		field_id = as.character(r9$parcid),
		plot_id = as.character(r9$plotid),
		crop = clean_crop(r9$cropid),
		seed_kg = seed_kg,
		variety_type = ifelse(!is.na(r9$g2_5a_KG) & as.numeric(r9$g2_5a_KG) > 0, "improved", ifelse(is.na(seed_kg), NA, "local"))
	)
	d7 <- d7[!is.na(d7$crop), ]
	d7 <- d7[!duplicated(d7[, c("hhid", "field_id", "plot_id", "crop")]), ]

	# Variety and seed source (Section G4, household x crop)
	v_raw <- ifelse(!is.na(r11$g4_8a), as.character(r11$g4_8a),
		ifelse(!is.na(r11$g4_8b), as.character(r11$g4_8b), as.character(r11$g4_8c)))
	d8 <- data.frame(
		hhid = as.character(r11$hhid),
		crop = clean_crop(r11$cropid),
		seed_source = tolower(trimws(as.character(r11$g4_5))),
		variety = trimws(v_raw)
	)
	d8 <- d8[!is.na(d8$crop), ]
	d8 <- d8[!duplicated(d8[, c("hhid", "crop")]), ]

	# Sales, residue, and prices (Section H, plot x crop)
	d9 <- data.frame(
		hhid = as.character(r12$hhid),
		field_id = as.character(r12$parcid),
		plot_id = as.character(r12$plotid),
		crop = clean_crop(r12$cropid),
		res_kg = as.numeric(r12$h5a) * as.numeric(r12$h5_conv),
		sold_kg = as.numeric(r12$h12a) * as.numeric(r12$h12_conv),
		prev_res_kg = as.numeric(r12$h7a) * as.numeric(r12$h7_conv),
		crop_price = as.numeric(r12$h13_KG),
		market_type = tolower(trimws(as.character(r12$h14)))
	)
	d9 <- d9[!is.na(d9$crop), ]
	d9 <- d9[!duplicated(d9[, c("hhid", "field_id", "plot_id", "crop")]), ]

	# Crop storage (Section I, household x crop)
	d10 <- data.frame(
		hhid = as.character(r13$hhid),
		crop = clean_crop(r13$cropid),
		stor_kg = as.numeric(r13$i4a) * as.numeric(r13$i4_conv)
	)
	d10 <- d10[!is.na(d10$crop), ]
	d10 <- d10[!duplicated(d10[, c("hhid", "crop")]), ]

	# Assemble all modules onto plot x crop records
	d <- merge(d6, d5, by = c("hhid", "field_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d7, by = c("hhid", "field_id", "plot_id", "crop"), all.x = TRUE)
	d <- merge(d, d9, by = c("hhid", "field_id", "plot_id", "crop"), all.x = TRUE)
	d <- merge(d, d3, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d8, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d10, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, fl_tot, by = "hhid", all.x = TRUE)

	# Compute per-ha rates and unit prices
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
	d$dmy_residue <- ifelse(ok_a & !is.na(d$res_kg), d$res_kg / d$field_size, NA_real_)
	d$crop_amount_sold <- d$sold_kg
	d$yield_marketable <- ifelse(ok_a & !is.na(d$sold_kg), d$sold_kg / d$field_size, NA_real_)
	d$residue_left <- ifelse(ok_a & !is.na(d$prev_res_kg), d$prev_res_kg / d$field_size, NA_real_)
	d$seed_rate <- ifelse(ok_a & !is.na(d$seed_kg), d$seed_kg / d$field_size, NA_real_)
	d$fertilizer_amount <- ifelse(ok_a & !is.na(d$fert_kg), d$fert_kg / input_ha, NA_real_)
	# N and P are only known for urea and DAP; NPK and the cotton and cereal complex have no grade
	Ncontent <- c(urea = 0.46, DAP = 0.18)
	Pcontent <- c(urea = 0, DAP = 0.201)
	d$N_fertilizer <- d$fertilizer_amount * Ncontent[d$fertilizer_type]
	d$P_fertilizer <- d$fertilizer_amount * Pcontent[d$fertilizer_type]
	d$K_fertilizer <- ifelse(is.na(d$N_fertilizer), NA, 0)
	d$fertilizer_price <- ifelse(!is.na(d$fert_val) & !is.na(d$fert_kg) & d$fert_kg > 0, d$fert_val / d$fert_kg, NA_real_)
	d$OM_amount <- ifelse(ok_a & !is.na(d$om_kg), d$om_kg / input_ha, NA_real_)
	d$OM_price <- d$om_val
	# storage is reported for the household and crop; only used if there is one plot with the crop
	k <- paste(d$hhid, d$crop)
	d$stor_kg[k %in% k[duplicated(k)]] <- NA
	d$dmy_storage <- ifelse(ok_a & !is.na(d$stor_kg), d$stor_kg / d$field_size, NA_real_)
	d$harv_kg <- d$res_kg <- d$sold_kg <- d$prev_res_kg <- d$seed_kg <- NULL
	d$fert_kg <- d$fert_val <- d$om_kg <- d$om_val <- d$stor_kg <- d$pct <- NULL

	# Community GPS coordinates (031_Coordinates.dta + 032_Section CA.dta)
	d_ca <- data.frame(
		cid = r32$cid,
		adm2 = trimws(as.character(r32$ca1)),
		adm3 = trimws(as.character(r32$ca2)),
		location = trimws(as.character(r32$ca3))
	)
	geo_src <- data.frame(
		cid = r31$cid,
		latitude = as.numeric(r31$ca4a1) + as.numeric(r31$ca4a2) / 60 + as.numeric(r31$ca4a3) / 3600,
		longitude = -(as.numeric(r31$ca4b1) + as.numeric(r31$ca4b2) / 60 + as.numeric(r31$ca4b3) / 3600),
		elevation = as.numeric(r31$ca4c),
		geo_from_source = TRUE
	)
	# Fix sign if longitude in r31 was already negative
	neg_lon <- as.numeric(r31$ca4b1) < 0
	geo_src$longitude[neg_lon] <- as.numeric(r31$ca4b1[neg_lon]) - as.numeric(r31$ca4b2[neg_lon]) / 60 - as.numeric(r31$ca4b3[neg_lon]) / 3600
	dd_geo <- merge(d_ca, geo_src, by = "cid", all = TRUE)
	dd_geo$cid <- NULL
	dd_geo <- dd_geo[!duplicated(dd_geo[, c("adm2", "adm3", "location")]), ]
	d <- merge(d, dd_geo, by = c("adm2", "adm3", "location"), all.x = TRUE)

	# Replace erroneous coordinates for 6 communities
	geo_fix <- data.frame(
		location = c("Tiere", "Zansoni", "Konseguela", "M'Pessoba", "N'golonianasso", "Bobola-Zangasso"),
		long = c(-5.406, -5.569, -5.880, -5.7169, -5.6832, -4.991),
		lat = c(11.899, 12.6090, 12.4068, 12.666, 12.4229, 12.539)
	)
	d <- merge(d, geo_fix, by = "location", all.x = TRUE)
	i_fix <- !is.na(d$long)
	d$longitude[i_fix] <- d$long[i_fix]
	d$latitude[i_fix] <- d$lat[i_fix]
	d$geo_from_source[i_fix] <- FALSE
	d$geo_source <- ifelse(i_fix, "added by the first contributor; source not recorded", NA)
	d$long <- d$lat <- NULL

	# Map yield_part by crop
	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "pearl millet", "millet", "finger millet", "rice", "wheat", "fonio", "white fonio")] <- "grain"
	d$yield_part[d$crop %in% c("groundnut", "cowpea", "bambara groundnut", "soybean", "common bean", "chickpea", "pea", "pigeon pea", "sesame", "sunflower", "coffee")] <- "seed"
	d$yield_part[d$crop == "cotton"] <- "lint"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato", "carrot", "beetroot", "root")] <- "roots"
	d$yield_part[d$crop %in% c("yam", "potato")] <- "tubers"
	d$yield_part[d$crop %in% c("onion", "shallot", "garlic")] <- "bulbs"
	d$yield_part[d$crop %in% c("tomato", "pepper", "okra", "eggplant", "african eggplant", "zucchini", "watermelon", "mango", "banana", "papaya", "orange", "oil palm", "cashew", "guava", "pumpkin")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "amaranth", "bitter leaf", "roselle", "tobacco", "forage crop")] <- "leaves"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop == "pasture"] <- "aboveground biomass"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$country <- "Mali"
	d$adm1 <- "Sikasso"
	d$currency <- "XOF"
	d$plot_id <- paste(d$field_id, d$plot_id, sep = "-")
	d$field_id <- NULL
	d$trial_id <- "1"
	d$survey_year <- 2014L
	d$planting_date <- "2013"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
