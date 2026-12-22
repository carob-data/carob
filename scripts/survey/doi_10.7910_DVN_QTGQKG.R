# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# insecticide_product: b new, beysi, borghal, carothon, daman, dawalnash, delvit, foster, fulwarshi, fungoraze, infosel, inrocent, iris, khot, kisan, luster, maitrin, pannashak, perfect, planofix, radra, rama parnak, rcm, sabus, samus, sarpanch, sayfto slokine, shev mishrai, sigma magic, super ultra, tone1, triguard, ujwala (reported local pesticide trade names without confident active-ingredient match)
# herbicide_product: ankur, hb11, khot, kisan, lokrya brend, panira, patela, poltrin, super fast (reported local herbicide trade names without confident active-ingredient match)

carob_script <- function(path) {

"
Nature+ Quantitative Baseline Survey, India

In 2023, the Nature Positive Solutions (Nature+) Baseline survey was conducted in India, specifically focusing on the districts of Ahmednagar, Nashik, and Nandurbar in Maharashtra. The primary objective of the study was to assess the socio-economic conditions and agricultural systems in these regions, establishing a baseline to guide ongoing Nature+ interventions.  The survey encompassed 1,228 smallholder farmer households, comprising 610 treated and 618 control households. Data collection utilized a two-stage sampling method and evaluated a range of variables, including socio-economic characteristics, agricultural practices, land use, nutrition, and the adoption of Nature+ practices. This comprehensive data will facilitate the assessment of Nature+ impacts on inclusion, poverty alleviation, food security, livelihoods, and environmental sustainability. In addition, the survey included interviews with 27 communities, gathering information on socio-demographic characteristics, access to essential services, land ownership patterns, agricultural practices, extension services, and community-wide shocks. All monetary values are reported in Indian Rupees (INR).
"

issues <- "
	SecK (crop inputs/outputs) lacks season and variety keys; joined to SecF-SecI crop-area tables by household, parcel, and crop.
	Some crop yields (e.g. groundnut 24710 kg/ha, pea 12355 kg/ha) and low yields (garlic, papaya, black gram) reflect likely unit-entry errors in SecK; kept as reported.
	Some crop_price values (e.g. >1000 INR/kg on 100-kg sack entries) likely reflect total revenue entered as unit price; kept as reported.
"

notes <- "
	Coordinates assigned at block centroid (Akole, Igatpuri, Shahada) with geo_from_source = FALSE.
	SecE irrigation water volume (e33, liters per parcel) converted to mm using parcel area; e35/e36 mapped to land_prep_traction and harvest_method.
	Zabid (Zaid) season mapped to early wet; perennial crops left with season = NA.
	Harvest, sales, and seed quantities reported in non-mass units (Liter, Unit or Piece) set to NA.
	SecK pesticide/herbicide brands mapped to active ingredients where identifiable and reclassified across insecticide, fungicide, and herbicide; fertilizer entries (URIA, ZINC, NPK1) removed from pesticide columns.
	Not processed: k13, k17, k21, k25 (OM, fertilizer, pesticide, and herbicide quantities lack unit columns and mix bags/kg or L/mL of formulated product); Community.dta, SecC, SecD, SecJ, SecL-SecV (non-crop socio-economic, consumption, livestock, energy, waste, and shock modules).
"

	uri <- "doi:10.7910/DVN/QTGQKG"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "IFPRI",
		publication = NA,
		project = "Nature+",
		carob_date = "2026-03-24",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "SecA_Cover.dta"]
	f2 <- ff[basename(ff) == "SecB_Roster_&_Employment.dta"]
	f3 <- ff[basename(ff) == "SecE_Parcel.dta"]
	f4 <- ff[basename(ff) == "SecF_Crop_Area_Khalif.dta"]
	f5 <- ff[basename(ff) == "SecG_Crop_Area_Rabi.dta"]
	f6 <- ff[basename(ff) == "SecH_Crop_Area_Zabid.dta"]
	f7 <- ff[basename(ff) == "SecI_Crop_Area_Trees.dta"]
	f8 <- ff[basename(ff) == "SecK_Crop_Input_Output.dta"]

	# Household cover and geographic identifiers
	r1 <- carobiner::read.dta(f1)
	# Household roster (members, head demographics)
	r2 <- carobiner::read.dta(f2)
	# Parcel tenure, irrigation, land preparation, and harvesting
	r3 <- carobiner::read.dta(f3)
	# Seasonal crop areas: Kharif, Rabi, Zaid (Zabid), and perennials
	r4 <- carobiner::read.dta(f4)
	r5 <- carobiner::read.dta(f5)
	r6 <- carobiner::read.dta(f6)
	r7 <- carobiner::read.dta(f7)
	# Crop inputs, harvest, sales, and prices
	r8 <- carobiner::read.dta(f8)

	# Household cover
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		adm1 = "Maharashtra",
		adm2 = carobiner::replace_values(as.character(r1$A1_District), "Nasik", "Nashik"),
		adm3 = as.character(r1$A3_Block),
		location = as.character(r1$A2_Cluster),
		treatment = tolower(as.character(r1$A5_VillageType)),
		is_head = ifelse(r1$a11_1 == "Yes", TRUE, ifelse(r1$a11_1 == "No", FALSE, NA))
	)

	# Household size and head demographics from roster (b2 == 1 is household head)
	hh_cnt <- as.data.frame(table(hhid = as.character(r2$hhid)), responseName = "hh_size")
	hh_cnt$hhid <- as.character(hh_cnt$hhid)
	r2h <- r2[!is.na(r2$b2) & r2$b2 == 1, ]
	r2h <- r2h[!duplicated(r2h$hhid), ]
	d2 <- data.frame(
		hhid = as.character(r2h$hhid),
		sex = tolower(trimws(as.character(r2h$b1))),
		age = as.numeric(r2h$b3),
		education = trimws(as.character(r2h$b4))
	)
	d2 <- merge(hh_cnt, d2, by = "hhid", all = TRUE)

	# Combine seasonal crop-area sheets (areas are reported in acres)
	ac_to_ha <- 0.4046863
	d47 <- rbind(
		data.frame(hhid = as.character(r4$hhid), field_id = as.character(r4$Parcel_id),
			crop_raw = as.character(r4$crop_name), variety = as.character(r4$variety_name),
			area_ha = as.numeric(r4$f5_Quantity) * ac_to_ha, season = "kharif"),
		data.frame(hhid = as.character(r5$hhid), field_id = as.character(r5$Parcel_id),
			crop_raw = as.character(r5$crop_name), variety = as.character(r5$variety_name),
			area_ha = as.numeric(r5$g5_Quantity) * ac_to_ha, season = "rabi"),
		data.frame(hhid = as.character(r6$hhid), field_id = as.character(r6$Parcel_id),
			crop_raw = as.character(r6$crop_name), variety = as.character(r6$variety_name),
			area_ha = as.numeric(r6$h5_Quantity) * ac_to_ha, season = "early wet"),
		data.frame(hhid = as.character(r7$hhid), field_id = as.character(r7$Parcel_id),
			crop_raw = as.character(r7$cropid), variety = as.character(r7$variety_name),
			area_ha = as.numeric(r7$i5_Quantity) * ac_to_ha, season = NA_character_)
	)
	d47$variety <- trimws(d47$variety)
	d47$variety[d47$variety %in% c("", ".")] <- NA

	# Parcel area (max seasonal cropped area per parcel) and household total cropland
	pa_s <- stats::aggregate(area_ha ~ hhid + field_id + season,
		data = transform(d47, season = ifelse(is.na(season), "perennial", season)),
		FUN = sum, na.rm = TRUE)
	pa <- stats::aggregate(area_ha ~ hhid + field_id, data = pa_s, FUN = max, na.rm = TRUE)
	names(pa)[3] <- "parcel_ha"

	# Aggregate crop areas to unique (hhid, field_id, crop_raw) so SecK joins without cartesian duplication
	uniq_join <- function(x) {
		x <- unique(x[!is.na(x) & x != ""])
		if (length(x) == 0) NA_character_ else paste(x, collapse = "; ")
	}
	d47_key <- paste(d47$hhid, d47$field_id, d47$crop_raw, sep = "\r")
	d_area <- do.call(rbind, lapply(split(d47, d47_key), function(x) {
		data.frame(
			hhid = x$hhid[1],
			field_id = x$field_id[1],
			crop_raw = x$crop_raw[1],
			field_size = if (all(is.na(x$area_ha))) NA_real_ else mean(x$area_ha, na.rm = TRUE),
			variety = uniq_join(x$variety),
			season = uniq_join(x$season)
		)
	}))
	rownames(d_area) <- NULL

	# Parcel management (e33 is water volume in liters per parcel; e34 is water spending in INR)
	r3p <- merge(r3, pa, by.x = c("hhid", "Parcel_id"), by.y = c("hhid", "field_id"), all.x = TRUE)
	d3 <- data.frame(
		hhid = as.character(r3p$hhid),
		field_id = as.character(r3p$Parcel_id),
		land_tenure = tolower(trimws(as.character(r3p$e3))),
		irrigated = ifelse(r3p$e29 == "Irrigated", TRUE, ifelse(r3p$e29 == "Rainfed", FALSE, NA)),
		irrigation_source = carobiner::replace_values(
			as.character(r3p$e30),
			c("Groundwater from wells", "Surface water (rivers and/or lakes)"),
			c("groundwater", "surface water"),
			must_have = FALSE
		),
		irrigation_method = carobiner::replace_values(
			as.character(r3p$e31),
			c("Surface Irrigation", "Sprinkler Irrigation", "Drip Irrigation", "Manual Irrigation", "Localized Irrigation"),
			c("surface", "sprinkler", "drip", "manual", "unknown"),
			must_have = FALSE
		),
		# 1 mm over 1 ha = 10,000 liters
		irrigation_amount = as.numeric(r3p$e33) / (r3p$parcel_ha * 10000),
		irrigation_cost = as.numeric(r3p$e34) / r3p$parcel_ha,
		land_prep_traction = ifelse(r3p$e35 == "Manual", "manual",
			ifelse(r3p$e35 == "Mechanized", "tractor", NA_character_)),
		harvest_method = tolower(as.character(r3p$e36)),
		owned_ha = ifelse(r3p$e3 %in% c("INHERITED", "PURCHASED", "CLEARED AND OCCUPIED",
			"GRANTED / ALLOCATED BY GOVERNMENT, LOCAL LEADER OR FARMER ORGANIZATION"), r3p$parcel_ha, 0)
	)
	d3$land_tenure[d3$land_tenure == ""] <- NA

	# Household total cropland and owned farmland (ha)
	hh_crop <- stats::aggregate(parcel_ha ~ hhid, data = pa, FUN = sum, na.rm = TRUE)
	names(hh_crop)[2] <- "cropland"
	hh_own <- stats::aggregate(owned_ha ~ hhid, data = d3, FUN = sum, na.rm = TRUE)
	names(hh_own)[2] <- "farmland_owned"
	d3$owned_ha <- NULL

	# Convert SecK mass units to kg (non-mass units Liter and Unit or Piece -> NA)
	unit_kg <- function(u) {
		ifelse(grepl("100 Kilo", u), 100,
		ifelse(grepl("200 Kilo", u), 200,
		ifelse(grepl("50 Kilo", u), 50,
		ifelse(grepl("25 Kilo", u), 25,
		ifelse(grepl("Gram", u), 0.001,
		ifelse(grepl("^Kilo$", u), 1, NA_real_))))))
	}

	# Inorganic fertilizer type (incorporating k16_Other)
	ft <- as.character(r8$k16)
	ft_oth <- trimws(as.character(r8$k16_Other))
	ft[ft == "Other" & ft_oth == "sufala1846"] <- "DAP"
	ft[ft == "Other" & ft_oth %in% c("Supla", "Samrat")] <- "NPK"
	ft[ft == "Other" & ft_oth == "Samrat , uria , calcium master"] <- "NPK; urea"
	ft <- carobiner::replace_values(ft,
		c("Urea", "D. Compound", "S. Compound", "Super D", "Yara (and other branded blends)", "Other"),
		c("urea", "D-compound", "S-compound", "DSP", "unknown", "unknown"),
		must_have = FALSE
	)

	# Organic matter type
	om_t <- carobiner::replace_values(as.character(r8$k12),
		c("Animal waste", "Plant waste", "Peat", "Human waste", "A combination"),
		c("animal dung", "crop residue", "peat/muck", "sludge", "unknown"),
		must_have = FALSE
	)

	# Map reported pesticide (k20) and herbicide (k24) brands to active ingredients and true classes
	k20 <- tolower(trimws(as.character(r8$k20)))
	k20[k20 == ""] <- NA
	k24 <- tolower(trimws(as.character(r8$k24)))
	k24[k24 == ""] <- NA

	ins_map <- c(
		"alpha" = "alpha-cypermethrin", "elfo" = "alpha-cypermethrin",
		"ashatap" = "acephate", "aashatap" = "acephate",
		"confidor" = "imidacloprid", "wikter" = "imidacloprid",
		"corogen" = "chlorantraniliprole", "kurajan" = "chlorantraniliprole", "kurjan" = "chlorantraniliprole",
		"danedar" = "carbofuran", "daneydar" = "carbofuran",
		"emamectin benzoat" = "emamectin benzoate", "emamectin benzoate" = "emamectin benzoate", "proclaim" = "emamectin benzoate",
		"hamla" = "chlorpyrifos; cypermethrin", "hamala" = "chlorpyrifos; cypermethrin",
		"indosulphone" = "endosulfan", "infosulphone" = "endosulfan",
		"karati" = "lambda-cyhalothrin", "katare" = "lambda-cyhalothrin",
		"monocroto" = "monocrotophos",
		"nimtel" = "azadirachtin", "organeem" = "azadirachtin",
		"rogor" = "dimethoate",
		"trishul" = "chlorpyrifos",
		"plonofix" = "planofix",
		"bayer" = "unknown", "fmc" = "unknown", "tata" = "unknown", "dupond" = "unknown"
	)
	herb_map <- c(
		"anu71" = "glyphosate", "glakfoshet" = "glyphosate", "glayfoshet" = "glyphosate", "roundup" = "glyphosate",
		"gramogen" = "paraquat dichloride", "gramogeb" = "paraquat dichloride",
		"golan targa super" = "quizalofop-ethyl", "tarkasuper" = "quizalofop-ethyl",
		"irs" = "acifluorfen, sodium salt", "ayerish" = "acifluorfen, sodium salt",
		"ayerith" = "acifluorfen, sodium salt", "ayerest" = "acifluorfen, sodium salt",
		"nimonigold" = "bispyribac-sodium",
		"sathi" = "pyrazosulfuron", "sati" = "pyrazosulfuron", "shatti" = "pyrazosulfuron", "swati" = "pyrazosulfuron",
		"weedivide" = "atrazine",
		"mahitnhi" = "unknown", "herbicide" = "unknown", "tannashk" = "unknown"
	)
	fung_map <- c("m45" = "mancozeb", "copper" = "copper")
	not_pest <- c("uria", "zinc", "fruit fertilizer", "npk1")

	ins_prod <- ifelse(k20 %in% c(names(fung_map), names(herb_map), not_pest), NA_character_,
		ifelse(k20 %in% names(ins_map), unname(ins_map[k20]), k20))
	# Insecticides misfiled in k24 (herbicide column)
	ins_from_k24 <- ifelse(k24 %in% names(ins_map), unname(ins_map[k24]), NA_character_)
	ins_prod <- ifelse(is.na(ins_prod), ins_from_k24,
		ifelse(!is.na(ins_from_k24) & ins_from_k24 != ins_prod, paste(ins_prod, ins_from_k24, sep = "; "), ins_prod))

	herb_prod <- ifelse(k24 %in% c(names(ins_map), names(fung_map), not_pest), NA_character_,
		ifelse(k24 %in% names(herb_map), unname(herb_map[k24]), k24))
	herb_from_k20 <- ifelse(k20 %in% names(herb_map), unname(herb_map[k20]), NA_character_)
	herb_prod <- ifelse(is.na(herb_prod), herb_from_k20,
		ifelse(!is.na(herb_from_k20) & herb_from_k20 != herb_prod, paste(herb_prod, herb_from_k20, sep = "; "), herb_prod))

	fung_prod <- ifelse(k20 %in% names(fung_map), unname(fung_map[k20]), NA_character_)

	d8 <- data.frame(
		hhid = as.character(r8$hhid),
		field_id = as.character(r8$Parcel_id),
		crop_raw = as.character(r8$crop_name),
		variety_type = tolower(as.character(r8$k6)),
		seed_kg = as.numeric(r8$k10_Quantity) * unit_kg(as.character(r8$k10_Unit)),
		seed_spend = as.numeric(r8$k9),
		OM_used = ifelse(r8$k11 == "Yes", TRUE, ifelse(r8$k11 == "No", FALSE, NA)),
		OM_type = om_t,
		OM_spend = as.numeric(r8$k14),
		fertilizer_used = ifelse(r8$k15 == "Yes", TRUE, ifelse(r8$k15 == "No", FALSE, NA)),
		fertilizer_type = ft,
		fert_spend = as.numeric(r8$k18),
		insecticide_used = ifelse(r8$k19 == "Yes", TRUE, ifelse(r8$k19 == "No", FALSE, NA)),
		insecticide_product = ins_prod,
		ins_spend = as.numeric(r8$k22),
		fungicide_product = fung_prod,
		herbicide_used = ifelse(r8$k23 == "Yes", TRUE, ifelse(r8$k23 == "No", FALSE, NA)),
		herbicide_product = herb_prod,
		herb_spend = as.numeric(r8$k26),
		harv_kg = as.numeric(r8$k28_Quantity) * unit_kg(as.character(r8$k28_Unit)),
		sold_kg = as.numeric(r8$k31_Quantity) * unit_kg(as.character(r8$k31_Unit)),
		# k32 is unit price per k31_Unit
		crop_price = as.numeric(r8$k32) / unit_kg(as.character(r8$k31_Unit))
	)
	d8$crop_price[!is.na(d8$crop_price) & d8$crop_price <= 0] <- NA
	d8$fungicide_used <- !is.na(d8$fungicide_product)

	# Assemble final table: crop-parcel records merged with parcel and household tables
	d <- merge(d_area, d8, by = c("hhid", "field_id", "crop_raw"), all = TRUE)
	d <- merge(d, d3, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, hh_crop, by = "hhid", all.x = TRUE)
	d <- merge(d, hh_own, by = "hhid", all.x = TRUE)

	d <- d[!is.na(d$crop_raw), ]

	# Convert total quantities and expenditures to per-ha rates
	area <- ifelse(!is.na(d$field_size) & d$field_size > 0, d$field_size, NA_real_)
	d$yield <- d$harv_kg / area
	d$yield_marketable <- d$sold_kg / area
	d$seed_rate <- d$seed_kg / area
	d$seed_cost <- d$seed_spend / area
	d$OM_cost <- d$OM_spend / area
	d$fertilizer_cost <- d$fert_spend / area
	d$insecticide_cost <- d$ins_spend / area
	d$herbicide_cost <- d$herb_spend / area
	d$harv_kg <- d$sold_kg <- d$seed_kg <- d$seed_spend <- NULL
	d$OM_spend <- d$fert_spend <- d$ins_spend <- d$herb_spend <- NULL

	# Standardize crop names
	d$crop <- carobiner::replace_values(
		tolower(trimws(d$crop_raw)),
		c("acacia spp", "barnyard millet", "chick pea", "cluster bean", "cow pea",
		  "cucumber and gherkin", "deshi mango", "hyacinth bean", "lentils", "lime/lemon",
		  "moong or mung bean, green gram", "onions", "other cereals", "other plants",
		  "other pulses and nuts", "other roots, tubers", "other vegetables",
		  "peanuts or groundnuts", "pigeon pea/red gram", "wild nuts and seeds",
		  "wild trees and perennial crops"),
		c("acacia", "millet", "chickpea", "guar", "cowpea",
		  "cucumber", "mango", "lablab", "lentil", "lemon",
		  "mung bean", "onion", "cereal", "unknown",
		  "pulse", "root", "vegetable",
		  "groundnut", "pigeon pea", "unknown",
		  "unknown"),
		must_have = FALSE
	)
	d$crop_raw <- NULL

	# Assign crop-appropriate yield_part
	d$yield_part <- "none"
	d$yield_part[d$crop %in% c("maize", "millet", "finger millet", "pearl millet", "rice", "sorghum", "wheat", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("black gram", "chickpea", "cowpea", "groundnut", "guar", "lablab", "lentil", "mung bean", "pea", "pigeon pea", "pulse", "soybean")] <- "seed"
	d$yield_part[d$crop %in% c("banana", "cardamom", "cucumber", "eggplant", "grape", "guava", "lemon", "mango", "papaya", "tomato")] <- "fruit"
	d$yield_part[d$crop %in% c("garlic", "onion")] <- "bulbs"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop %in% c("radish", "root")] <- "roots"
	d$yield_part[d$crop == "ginger"] <- "rhizome"
	d$yield_part[d$crop == "sugarcane"] <- "stems"

	# Block-centroid coordinates (Maharashtra: Akole, Shahada, Igatpuri)
	geo <- data.frame(
		adm3 = c("Akole", "Shahada", "Igatpuri"),
		longitude = c(74.0047, 74.4742, 73.5718),
		latitude = c(19.5364, 21.5530, 19.7052)
	)
	d <- merge(d, geo, by = "adm3", all.x = TRUE)

	d$country <- "India"
	d$currency <- "INR"
	d$survey_year <- 2023L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$trial_id <- paste(d$adm3, d$hhid, sep = "-")

	d <- unique(d)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
