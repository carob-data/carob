# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# erosion_control: measures used to control soil erosion on the field (also proposed for other survey scripts)

carob_script <- function(path) {

"
Nature+ Quantitative Baseline Survey, India

In 2023, the Nature Positive Solutions (Nature+) Baseline survey was conducted in India, specifically focusing on the districts of Ahmednagar, Nashik, and Nandurbar in Maharashtra. The primary objective of the study was to assess the socio-economic conditions and agricultural systems in these regions, establishing a baseline to guide ongoing Nature+ interventions.  The survey encompassed 1,228 smallholder farmer households, comprising 610 treated and 618 control households. Data collection utilized a two-stage sampling method and evaluated a range of variables, including socio-economic characteristics, agricultural practices, land use, nutrition, and the adoption of Nature+ practices. This comprehensive data will facilitate the assessment of Nature+ impacts on inclusion, poverty alleviation, food security, livelihoods, and environmental sustainability. In addition, the survey included interviews with 27 communities, gathering information on socio-demographic characteristics, access to essential services, land ownership patterns, agricultural practices, extension services, and community-wide shocks. All monetary values are reported in Indian Rupees (INR).
"

issues <- "
	Yields are not included. The harvest quantities (k28) give yields that are far too low: the median is about 250 kg/ha for rice and 370 kg/ha for maize, where 2000 kg/ha or more would be expected. The reported value of the harvest (k29) is low in the same way (median about 10,000 INR/ha for cereals), so this is not only a problem of units. The amounts sold per ha are not included for the same reason.
	The crop input and output file (SecK) has one or more records per household, parcel and crop, but no season or variety. The crop area files (SecF to SecI) have one record per season, crop and variety. They can only be linked by household, parcel and crop. This script makes one record per household, parcel and crop, with the areas, harvests, sales and seed summed. The amounts per ha are only computed if SecK has a single record for the crop on the parcel, or as many records as the area files; otherwise they are NA (135 of 2,606 records).
	229 records are in SecK only and have no crop area; 485 records are in the area files only and have no inputs or harvest.
	Some unit prices (k32) seem to be for a quintal, or to be the total revenue, and not for the unit in which the sale was reported; crop_price was kept as reported (k32 divided by the weight of the sales unit).
	The amounts of organic fertilizer, inorganic fertilizer, pesticide and herbicide (k13, k17, k21, k25) should be in kg, but the most frequent values are 1, 2 and 10 (the median for inorganic fertilizer is 2), so they seem to be bags or other packages. These amounts were not used.
	The irrigation water amounts (e33, in liters per parcel in 12 months) are far too low (median 5,000 liters; less than 1 mm on the median parcel) and were not used.
	The brand names of pesticides and herbicides are free text. They were translated to active ingredients where the brand could be recognized, and set to 'unknown' otherwise. The most frequent names that could not be recognized are 'alpha' (355 records) and 'nimtel' (67). Products reported under pesticides that are herbicides (and vice versa) were moved; fertilizers and growth regulators reported as pesticides were set to NA.
"

notes <- "
	One record is a crop on a parcel of a household in the 12 months before the survey. season lists the seasons in which the crop was grown on the parcel (kharif, rabi, and early wet for the summer, zabid or zaid, season); it is NA for trees and perennials.
	The villages are either 'treated' or 'control' villages of the Nature+ project (A5_VillageType). This is a baseline survey, before the intervention, and the village type was not used.
	sex, age and education are for the household head; is_head says whether the respondent was the head.
	Coordinates are for the block (Akole, Igatpuri, Shahada); the data have no coordinates.
	Harvest, sales and seed quantities reported in liters or as 'unit or piece' were set to NA.
	Labour (days in 12 months) is reported for the parcel. It is only used if a single crop was grown on the parcel.
	fertilizer_type 'Yara (and other branded blends)' was set to 'unknown'. 'Samrat' and 'Supla' (Suphala) are NPK blends; 'sufala1846' was set to DAP.
	Not processed: the harvest (k28) and the amount sold (k31), because they give implausibly low yields (see issues); post-harvest loss (k30), value of the harvest (k29), reason for using traditional varieties (k7), trend in pesticide use (k27), time to the parcel (e2, in classes), whether there is soil erosion (e26), energy source for pumping (e32), parcel rent (e4, e7), tree counts and uses (i6 to i9); Community.dta, and sections C, D, J and L to V (employment, pollination, livestock, transfers, food, non-food, income, energy, assets, waste, shocks).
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
		carob_LLM = "Claude Opus 5.6",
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
	# the parcel area has a value label (for "do not know") and needs to be read as number
	r3$e1_quantity <- carobiner::read.dta(f3, FALSE)$e1_quantity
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
		is_head = r1$a11_1 == "Yes"
	)

	# Household size, and sex, age and education of the head (b2 == 1) from the roster
	r2$hhid <- as.character(r2$hhid)
	hh_cnt <- aggregate(r2$pid, r2["hhid"], length)
	names(hh_cnt)[2] <- "hh_size"
	r2h <- r2[!is.na(r2$b2) & r2$b2 == 1, ]
	r2h <- r2h[!duplicated(r2h$hhid), ]
	d2 <- data.frame(
		hhid = r2h$hhid,
		sex = tolower(trimws(as.character(r2h$b1))),
		age = as.numeric(r2h$b3),
		education = tolower(trimws(as.character(r2h$b4)))
	)
	d2 <- merge(hh_cnt, d2, by = "hhid", all.x = TRUE)

	# Crop areas by season. All areas are reported in acres (f5_Unit, g5_Unit, h5_Unit and i5_Unit are always "Acres")
	d47 <- rbind(
		data.frame(hhid = as.character(r4$hhid), field_id = as.character(r4$Parcel_id),
			crop_raw = as.character(r4$crop_name), variety = as.character(r4$variety_name),
			area_ha = as.numeric(r4$f5_Quantity) * 0.404686, season = "kharif", mixed = r4$f3 == "Intercropped"),
		data.frame(hhid = as.character(r5$hhid), field_id = as.character(r5$Parcel_id),
			crop_raw = as.character(r5$crop_name), variety = as.character(r5$variety_name),
			area_ha = as.numeric(r5$g5_Quantity) * 0.404686, season = "rabi", mixed = r5$g3 == "Intercropped"),
		data.frame(hhid = as.character(r6$hhid), field_id = as.character(r6$Parcel_id),
			crop_raw = as.character(r6$crop_name), variety = as.character(r6$variety_name),
			area_ha = as.numeric(r6$h5_Quantity) * 0.404686, season = "early wet", mixed = r6$h3 == "Intercropped"),
		data.frame(hhid = as.character(r7$hhid), field_id = as.character(r7$Parcel_id),
			crop_raw = as.character(r7$cropid), variety = as.character(r7$variety_name),
			area_ha = as.numeric(r7$i5_Quantity) * 0.404686, season = "perennial", mixed = r7$i3 == "Intercropped")
	)
	d47$variety <- trimws(d47$variety)
	d47$variety[d47$variety %in% c("", ".")] <- NA

	crop_from <- c("acacia spp", "barnyard millet", "chick pea", "cluster bean", "cow pea",
		  "cucumber and gherkin", "deshi mango", "hyacinth bean", "lentils", "lime/lemon",
		  "moong or mung bean, green gram", "onions", "other cereals", "other plants",
		  "other pulses and nuts", "other roots, tubers", "other vegetables",
		  "peanuts or groundnuts", "pigeon pea/red gram", "wild nuts and seeds",
		  "wild trees and perennial crops")
	crop_to <- c("acacia", "millet", "chickpea", "guar", "cowpea",
		  "cucumber", "mango", "lablab", "lentil", "lemon",
		  "mung bean", "onion", "cereal", "unknown",
		  "pulse", "root", "vegetable",
		  "groundnut", "pigeon pea", "unknown",
		  "unknown")
	d47$crop <- carobiner::replace_values(tolower(trimws(d47$crop_raw)), crop_from, crop_to, must_have = FALSE)

	# intercrops: the other crops that were reported as intercropped on the same parcel in the same season
	d47$intercrops <- NA
	pss <- paste(d47$hhid, d47$field_id, d47$season)
	for (i in which(d47$mixed)) {
		oth <- unique(d47$crop[pss == pss[i] & d47$mixed & d47$crop != d47$crop[i] & d47$crop != "unknown"])
		if (length(oth) > 0) d47$intercrops[i] <- paste(sort(oth), collapse = ";")
	}
	d47$season[d47$season == "perennial"] <- NA

	# one record per household, parcel and crop; areas are summed over seasons and varieties
	key <- d47[, c("hhid", "field_id", "crop_raw")]
	d_area <- aggregate(d47["area_ha"], key, sum, na.rm = TRUE)
	names(d_area)[4] <- "field_size"
	d_area$field_size[d_area$field_size == 0] <- NA
	d_area$n_area <- aggregate(d47$area_ha, key, length)$x
	d47$variety[is.na(d47$variety)] <- ""
	d47$season[is.na(d47$season)] <- ""
	d47$intercrops[is.na(d47$intercrops)] <- ""
	pasteu <- function(x) paste(sort(unique(unlist(strsplit(x, ";")))), collapse = ";")
	d_area$variety <- aggregate(d47$variety, key, pasteu)$x
	d_area$season <- aggregate(d47$season, key, pasteu)$x
	d_area$intercrops <- aggregate(d47$intercrops, key, pasteu)$x
	d_area$variety[d_area$variety == ""] <- NA
	d_area$season[d_area$season == ""] <- NA
	d_area$intercrops[d_area$intercrops == ""] <- NA

	# Parcels
	parcel_ha <- as.numeric(r3$e1_quantity) * 0.404686
	owned <- r3$e3 %in% c("INHERITED", "PURCHASED", "CLEARED AND OCCUPIED",
			"GRANTED / ALLOCATED BY GOVERNMENT, LOCAL LEADER OR FARMER ORGANIZATION")
	ero <- data.frame(a = as.character(r3$e27_1), b = as.character(r3$e27_2), c = as.character(r3$e27_3))
	ero[is.na(ero) | ero == "None"] <- ""
	ero <- tolower(gsub(" \\(e.g. vetiver grass\\)", "", paste(ero$a, ero$b, ero$c, sep = ";")))
	ero <- gsub("ditche/swales", "ditches/swales", gsub("^;+|;+$", "", gsub(";+", ";", ero)))
	ero[ero == ""] <- NA
	# the question was only asked if there is soil erosion on the parcel (e26)
	ero[which(r3$e27_1 == "None")] <- "none"

	lab_hh <- rowSums(r3[, c("e11_Primary", "e11_Secondary", "e11_Tertiary", "e11_Quaternary")], na.rm = TRUE)
	oth <- r3$e14 * r3$e15
	oth[is.na(oth)] <- 0
	lab_hh <- lab_hh + oth
	lab_hired <- r3$e18 * r3$e19
	lab_hired[r3$e17 == "No"] <- 0
	lab_exch <- r3$e23 * r3$e24
	lab_exch[r3$e22 == "No"] <- 0

	d3 <- data.frame(
		hhid = as.character(r3$hhid),
		field_id = as.character(r3$Parcel_id),
		land_tenure = tolower(trimws(as.character(r3$e3))),
		irrigated = r3$e29 == "Irrigated",
		irrigation_source = carobiner::replace_values(
			as.character(r3$e30),
			c("Groundwater from wells", "Surface water (rivers and/or lakes)"),
			c("groundwater", "surface water"),
			must_have = FALSE
		),
		irrigation_method = carobiner::replace_values(
			as.character(r3$e31),
			c("Surface Irrigation", "Sprinkler Irrigation", "Drip Irrigation", "Manual Irrigation", "Localized Irrigation"),
			c("surface", "sprinkler", "drip", "manual", "unknown"),
			must_have = FALSE
		),
		irrigation_cost = as.numeric(r3$e34) / parcel_ha,
		land_prep_traction = ifelse(r3$e35 == "Manual", "manual",
			ifelse(r3$e35 == "Mechanized", "tractor", NA_character_)),
		harvest_method = tolower(as.character(r3$e36)),
		erosion_control = ero,
		plot_labour_hh = lab_hh,
		plot_labour_hired = lab_hired,
		plot_labour_exchange = lab_exch
	)
	d3$land_tenure[d3$land_tenure == ""] <- NA
	d3$irrigation_cost[which(d3$irrigated == FALSE)] <- 0

	# Household farmland, cultivated land and owned farmland (ha), from the parcel areas
	hh_land <- data.frame(hhid = d3$hhid, farmland = parcel_ha, cropland = parcel_ha * (r3$e6 == "Cultivated"), farmland_owned = parcel_ha * owned)
	hh_land <- aggregate(hh_land[, -1], hh_land["hhid"], sum, na.rm = TRUE)

	# Weight (kg) of the units used for seed, harvest and sales; NA for "Liter" and "Unit or Piece"
	unit_kg <- c(Kilo = 1, Gram = 0.001, `25 Kilo Sack` = 25, `50 Kilo Sack` = 50,
		`100 Kilo Sack / 1 Quintal` = 100, `200 Kilo Sack / 2 Quintal` = 200)

	# Inorganic fertilizer type (including k16_Other)
	ft <- as.character(r8$k16)
	ft_oth <- trimws(as.character(r8$k16_Other))
	ft[ft == "Other" & ft_oth == "sufala1846"] <- "DAP"
	ft[ft == "Other" & ft_oth %in% c("Supla", "Samrat")] <- "NPK"
	ft[ft == "Other" & ft_oth == "Samrat , uria , calcium master"] <- "NPK;urea"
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

	# Pesticide (k20) and herbicide (k24) brands. Recognized brands are translated to active ingredients.
	k20 <- tolower(trimws(as.character(r8$k20)))
	k20[k20 == ""] <- NA
	k24 <- tolower(trimws(as.character(r8$k24)))
	k24[k24 == ""] <- NA

	ins_map <- c(
		"ashatap" = "acephate", "aashatap" = "acephate",
		"confidor" = "imidacloprid", "wikter" = "imidacloprid",
		"corogen" = "chlorantraniliprole", "kurajan" = "chlorantraniliprole", "kurjan" = "chlorantraniliprole",
		"emamectin benzoat" = "emamectin benzoate", "emamectin benzoate" = "emamectin benzoate", "proclaim" = "emamectin benzoate",
		"hamla" = "chlorpyrifos;cypermethrin", "hamala" = "chlorpyrifos;cypermethrin",
		"indosulphone" = "endosulfan", "infosulphone" = "endosulfan",
		"karati" = "lambda-cyhalothrin", "katare" = "lambda-cyhalothrin",
		"monocroto" = "monocrotophos",
		"organeem" = "azadirachtin",
		"rogor" = "dimethoate"
	)
	herb_map <- c(
		"glakfoshet" = "glyphosate", "glayfoshet" = "glyphosate", "roundup" = "glyphosate",
		"gramogen" = "paraquat dichloride", "gramogeb" = "paraquat dichloride",
		"golan targa super" = "quizalofop-ethyl", "tarkasuper" = "quizalofop-ethyl",
		"nimonigold" = "bispyribac-sodium",
		"sathi" = "pyrazosulfuron", "sati" = "pyrazosulfuron", "shatti" = "pyrazosulfuron", "swati" = "pyrazosulfuron",
		# generic words for herbicide
		"herbicide" = "unknown", "tannashk" = "unknown", "anu71" = "unknown", "irs" = "unknown", "ayerish" = "unknown",
		"ayerith" = "unknown", "ayerest" = "unknown", "weedivide" = "unknown", "mahitnhi" = "unknown"
	)
	fung_map <- c("m45" = "mancozeb", "copper" = "copper")
	# fertilizers and a growth regulator, not pesticides
	not_pest <- c("uria", "zinc", "fruit fertilizer", "npk1", "plonofix", "planofix")

	ins_prod <- ins_map[k20]
	ins_prod[is.na(ins_prod) & !is.na(k20) & !(k20 %in% c(names(herb_map), names(fung_map), not_pest))] <- "unknown"
	i <- is.na(ins_prod) & k24 %in% names(ins_map)
	ins_prod[i] <- ins_map[k24[i]]

	herb_prod <- herb_map[k24]
	herb_prod[is.na(herb_prod) & !is.na(k24) & !(k24 %in% c(names(ins_map), names(fung_map), not_pest))] <- "unknown"
	i <- is.na(herb_prod) & k20 %in% names(herb_map)
	herb_prod[i] <- herb_map[k20[i]]

	fung_prod <- fung_map[k20]

	d8 <- data.frame(
		hhid = as.character(r8$hhid),
		field_id = as.character(r8$Parcel_id),
		crop_raw = as.character(r8$crop_name),
		variety_type = tolower(as.character(r8$k6)),
		seed_kg = as.numeric(r8$k10_Quantity) * unit_kg[as.character(r8$k10_Unit)],
		seed_spend = as.numeric(r8$k9),
		OM_used = r8$k11 == "Yes",
		OM_type = om_t,
		OM_spend = as.numeric(r8$k14),
		fertilizer_used = r8$k15 == "Yes",
		fertilizer_type = ft,
		fert_spend = as.numeric(r8$k18),
		insecticide_used = r8$k19 == "Yes",
		insecticide_product = unname(ins_prod),
		ins_spend = as.numeric(r8$k22),
		fungicide_product = unname(fung_prod),
		herbicide_used = r8$k23 == "Yes",
		herbicide_product = unname(herb_prod),
		herb_spend = as.numeric(r8$k26),
		harv_kg = as.numeric(r8$k28_Quantity) * unit_kg[as.character(r8$k28_Unit)],
		sold_kg = as.numeric(r8$k31_Quantity) * unit_kg[as.character(r8$k31_Unit)],
		# k32 is the price per sales unit (k31_Unit)
		crop_price = as.numeric(r8$k32) / unit_kg[as.character(r8$k31_Unit)]
	)
	d8$crop_price[which(d8$crop_price <= 0)] <- NA
	# k19 asks for "pesticides"; if the product is a fungicide, herbicide or fertilizer, no insecticide was used
	i <- which(d8$insecticide_used & is.na(d8$insecticide_product) & !is.na(k20))
	d8$insecticide_used[i] <- FALSE
	d8$fungicide_used <- !is.na(d8$fungicide_product)
	d8$herbicide_used[!is.na(d8$herbicide_product)] <- TRUE
	# spending is zero if the input was not used or the seed was not bought
	d8$seed_spend[which(r8$k8 == "No")] <- 0
	d8$OM_spend[which(r8$k11 == "No")] <- 0
	d8$fert_spend[which(r8$k15 == "No")] <- 0
	d8$herb_spend[which(r8$k23 == "No")] <- 0
	d8$ins_spend[which(r8$k19 == "No")] <- 0

	# one record per household, parcel and crop.
	# amounts are summed (NA if any is NA); logical variables are TRUE if any is TRUE; types are combined
	key <- d8[, c("hhid", "field_id", "crop_raw")]
	nums <- c("seed_kg", "seed_spend", "OM_spend", "fert_spend", "ins_spend", "herb_spend", "harv_kg", "sold_kg")
	k8 <- aggregate(d8[, nums], key, sum)
	k8$n_k <- aggregate(d8$harv_kg, key, length)$x
	k8$crop_price <- aggregate(d8$crop_price, key, median, na.rm = TRUE)$x
	for (v in c("OM_used", "fertilizer_used", "insecticide_used", "fungicide_used", "herbicide_used")) {
		k8[[v]] <- aggregate(d8[[v]], key, any, na.rm = TRUE)$x
		k8[[v]][aggregate(is.na(d8[[v]]), key, all)$x] <- NA
	}
	for (v in c("variety_type", "OM_type", "fertilizer_type", "insecticide_product", "fungicide_product", "herbicide_product")) {
		x <- d8[[v]]
		x[is.na(x)] <- ""
		k8[[v]] <- aggregate(x, key, pasteu)$x
		k8[[v]][k8[[v]] == ""] <- NA
	}
	# "unknown" adds nothing if a product is also known
	for (v in c("fertilizer_type", "insecticide_product", "herbicide_product", "OM_type")) {
		k8[[v]] <- gsub("^;|;$", "", gsub(";unknown$|^unknown;|;unknown;", ";", k8[[v]]))
	}
	k8$variety_type[grepl(";", k8$variety_type)] <- NA

	d <- merge(d_area, k8, by = c("hhid", "field_id", "crop_raw"), all = TRUE)
	d <- merge(d, d3, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, hh_land, by = "hhid", all.x = TRUE)

	# labour is for the parcel; only use it if there is one crop on the parcel
	pf <- paste(d$hhid, d$field_id)
	i <- pf %in% pf[duplicated(pf)]
	d$plot_labour_hh[i] <- d$plot_labour_hired[i] <- d$plot_labour_exchange[i] <- NA
	d$plot_labour <- d$plot_labour_hh + d$plot_labour_hired + d$plot_labour_exchange

	# amounts per ha. The SecK records can only be linked to the crop area if there is one SecK record
	# for the crop on the parcel, or as many as in the crop area files.
	area <- d$field_size
	area[which(d$n_k > 1 & d$n_k != d$n_area)] <- NA
	d$percentage_sold <- 100 * d$sold_kg / d$harv_kg
	d$percentage_sold[which(d$percentage_sold > 100)] <- NA
	d$seed_rate <- d$seed_kg / area
	d$seed_cost <- d$seed_spend / area
	d$OM_cost <- d$OM_spend / area
	d$fertilizer_cost <- d$fert_spend / area
	d$insecticide_cost <- d$ins_spend / area
	d$herbicide_cost <- d$herb_spend / area
	d$harv_kg <- d$sold_kg <- d$seed_kg <- d$seed_spend <- NULL
	d$OM_spend <- d$fert_spend <- d$ins_spend <- d$herb_spend <- NULL
	d$n_k <- d$n_area <- NULL

	d$crop <- carobiner::replace_values(tolower(trimws(d$crop_raw)), crop_from, crop_to, must_have = FALSE)
	d$crop_raw <- NULL

	d$yield_part <- "none"
	d$yield_part[d$crop %in% c("maize", "millet", "finger millet", "pearl millet", "rice", "sorghum", "wheat", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("black gram", "chickpea", "cowpea", "groundnut", "guar", "lablab", "lentil", "mung bean", "pea", "pigeon pea", "pulse", "soybean")] <- "seed"
	d$yield_part[d$crop %in% c("banana", "cardamom", "cucumber", "eggplant", "grape", "guava", "lemon", "mango", "papaya", "tomato")] <- "fruit"
	d$yield_part[d$crop %in% c("garlic", "onion")] <- "bulbs"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop %in% c("radish", "root")] <- "roots"
	d$yield_part[d$crop == "ginger"] <- "rhizome"
	d$yield_part[d$crop == "sugarcane"] <- "stems"

	# Coordinates of the block (Maharashtra: Akole, Shahada, Igatpuri)
	geo <- data.frame(
		adm3 = c("Akole", "Shahada", "Igatpuri"),
		longitude = c(74.0047, 74.4742, 73.5718),
		latitude = c(19.5364, 21.5530, 19.7052)
	)
	d <- merge(d, geo, by = "adm3", all.x = TRUE)
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"

	d$country <- "India"
	d$currency <- "INR"
	d$survey_year <- 2023L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- "1"

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
