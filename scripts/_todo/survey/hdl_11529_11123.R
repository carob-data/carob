# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# season: "belg", "meher" (as in hdl:11529/10548305)

## NEW VARIABLES
# erosion_control: structures to control erosion on the plot (as in the TAMASA surveys, hdl:11529/10548039)

carob_script <- function(path) {

"
Pathways to sustainable intensification in Eastern and Southern Africa - Ethiopia 2015

The Adoption Pathways project was part of a portfolio of projects that has contributed to the broader theme of sustainable intensification research led by the International Maize and Wheat Improvement Center (CIMMYT) and made possible by the contribution of several teams from national and international research groups brought together by funding from the Australian Centre for International Agricultural Research (ACIAR). The project was undertaken in the five Eastern and Southern African countries of Ethiopia, Kenya, Malawi, Mozambique and Tanzania. This file is the Ethiopia 2015 plot-level crop production module.
"

issues <- "
	The harvest is in 'local units'. These are kg: the sums by household and crop match the harvest in kg in Module 3 Part B.
	The files do not say in which calendar year the Belg crops were planted.
	The coordinates are approximate locations of the districts, not of the farms.
	The product that was weighed (fresh or dry leaves, pods or seeds) is not given for khat, coffee and groundnut.
"

notes <- "
	One record for each crop on a sub-plot in a season (Belg or Meher, 2014/15).
	hhid is the household code of the panel; this is the third wave (panel 3).
	The harvest is the dry harvest and the green or fresh harvest (in dry equivalent for grains), as in Module 3 Part B.
	Yield is the harvest divided by the area of the sub-plot and the share of the crop in that area.
	Yield is NA if the share of an intercrop is not known or zero.
	Harvests of zero were set to NA.
	Yields below 10 kg/ha, and above 15 t/ha (cereals), 5 t/ha (legumes, oilseeds) and 60 t/ha (other crops), were set to NA.
	The harvest of enset was not used: it is not clear if this is the number of plants or a processed product.
	Region, zone and district are from Module 10 Part D. Codes of four zones have no label; the names are from the districts.
	Fertilizer, manure and seed were divided by the area of the sub-plot (seed: the area of the crop).
	Above 1000 (fertilizer), 100000 (manure) and 250 (seed) kg/ha they were set to NA.
	insecticide_used is the use of pesticides other than herbicides.
	seed_rate is only given for grain crops, because seed is in kg or in number.
	Labour is in person-days for ploughing, planting, weeding, harvesting and threshing on the sub-plot, for all its crops.
	Labour of more than 365 days was set to NA.
	The distance to the field was computed from walking minutes, at 5 km/h.
	crop_price is the mean of the sales by the household, weighted by quantity. Grain prices above 60 birr/kg were removed.
	Fallow and grazing land, and records without a crop, were removed.
	The animals of the household are in the long format (hhid, animal, heads).
	NOT PROCESSED: soil depth classes, amounts and costs of pesticides, credit, assets, income, food, shocks, decision making.
	MISSING: moisture of the harvest, planting and harvest dates, age and sex of the household head.
"

	uri <- "hdl:11529/11123"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=4,
		data_organization = "CIMMYT;EIAR;SUA;EGERTON;EMU",
		publication = NA,
		project = "Adoption Pathways",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	r_plot <- haven::read_sav(ff[basename(ff) == "Part 6A1_A7 Plot level crop production data - BLURRED.sav"])
	r_hh <- haven::read_sav(ff[grepl("Module 2 PART A.*BLURRED 2.sav$", basename(ff))])
	r_loc <- haven::read_dta(ff[grepl("^Module 10 +PART D", basename(ff))])
	r_price <- haven::read_dta(ff[grepl("^Module 3 +part C", basename(ff))])
	r_animal <- haven::read_dta(ff[grepl("^Module 11 PART A", basename(ff))])

	varieties <- attr(r_plot$CROPVAR1, "labels")
	r <- as.data.frame(haven::zap_labels(r_plot))
	r[r == -99 | r == -88 | r == -77] <- NA

	crops <- data.frame(
		code = c(1:14, 20:32, 34:53, 60:61, 109),
		crop = c("maize", "common bean", "soybean", "pigeon pea", "groundnut", "teff", "teff", "teff", "wheat", "wheat", "barley", "sorghum", "finger millet", "pearl millet",
			"rice", "faba bean", "lentil", "grass pea", "chickpea", "chickpea", "pea", "niger", "sunflower", "sesame", "linseed", "rapeseed", "lupin",
			"cassava", "potato", "sweetpotato", "onion", "garlic", "chili pepper", "tomato", "ginger", "cabbage", "carrot", "coffee", "khat", "banana", "orange", "mango", "gesho", "enset", "sugarcane", "eucalyptus", "avocado",
			"cowpea", "kale", "papaya")
	)
	other_crops <- c(kale="kale", kaie="kale", kal="kale", cale="kale", "kale (yeabesha gomen0"="kale", "kale(yeabesha gomen)"="kale", "habesh  gomen"="kale",
		eqleputes="eucalyptus", eucalyptus="eucalyptus", "tree eucalyptus"="eucalyptus", bahirzaf="eucalyptus", papaya="papaya", papaye="papaya", pumpkin="pumpkin",
		"green pepper"="chili pepper", pepper="chili pepper", berbereye="chili pepper", "oats/aja/"="oats", bamboo="bamboo", adenguare="common bean", foseliya="common bean",
		"sun flower(suf)"="sunflower", abokado="avocado", abukado="avocado", avocado="avocado", avoccado="avocado", mango="mango", zengada="sorghum")
	# the codes for the previous crop differ from those for the crop
	previous <- crops$crop[match(r$cropgrown2013_14, crops$code)]
	previous[which(r$cropgrown2013_14 == 6)] <- "cowpea"
	previous[which(r$cropgrown2013_14 == 28)] <- "sesame"
	previous[which(r$cropgrown2013_14 == 53)] <- "lablab"
	previous[which(r$cropgrown2013_14 == 61)] <- "teff"

	stress <- c("pests", "disease", "excess water", "drought", "frost", "hail", "farm animals", "drought", "wind", "other")
	stresses <- cbind(stress[ifelse(r$stress1 == 0, NA, r$stress1)], stress[ifelse(r$stress2 == 0, NA, r$stress2)])
	stresses <- apply(stresses, 1, function(i) paste(sort(unique(i)), collapse=";"))
	stresses[stresses == ""] <- ifelse(r$stressinc2[stresses == ""] == 0, "none", NA)

	control <- c("terraces", NA, "grass strips", "trees", NA, NA, "soil bunds", "stone bunds", NA, NA, NA, NA, NA, NA, "box ridges")
	controls <- sapply(r[, c("SOILWTRCNSRV1", "SOILWTRCNSRV2", "SOILWTRCNSRV3")], function(i) control[ifelse(i == 0, NA, i)])
	controls <- apply(controls, 1, function(i) paste(sort(unique(i)), collapse=";"))
	controls[controls == ""] <- ifelse(r$SOILWTRCNSRV1[controls == ""] == 0, "none", NA)

	family <- c("mandaymenldpr", "mandaywomldpr", "mandaychip", "mandaymenwed", "mandaywomwed", "mandaychiwed", grep("^MdH|^MdT", names(r), value=TRUE))
	hired <- c("Mhirlaborlandpr", "Whirlaborlandpr", "Mhirlaborweed", "Whirlaborweed", grep("^[MF]HHLC|^[MF]THLC", names(r), value=TRUE))
	# a sum is only complete if the labour for land preparation and weeding is known
	no_family <- is.na(r$mandaymenldpr) | (is.na(r$mandaymenwed) & !(r$WEEDFREQ %in% 0))
	no_hired <- is.na(r$Mhirlaborlandpr) | is.na(r$Mhirlaborweed)

	p <- data.frame(
		hhid = as.character(r$HHLDID),
		plot_id = paste0(r$M3A2, "-", r$M3A3),
		season = c("belg", "meher")[r$Season],
		field_size = r$PLOTSIZEHA,
		field_distance = r$PLOTDIST / 60 * 5,
		land_tenure = c("owned", "rented in", "rented out", "borrowed in", "borrowed out", "other")[r$plottenure],
		land_ownedby = c("household head", "spouse", "head and spouse", "other household member", "other")[r$hhownplt],
		intercropped = !is.na(r$CROPGRWN2) | r$INTERCRP == 1,
		previous_crop = previous,
		residue_prevcrop_used = ifelse(r$CRPRESIDUE %in% 0:1, r$CRPRESIDUE == 1, NA),
		previous_crop_residue_perc = ifelse(r$CRPRESIDUE %in% 0, 0, r$perccropresid),
		planting_method = c("line sowing", "broadcasting")[r$plntmetod],
		soil_quality = c("good", "medium", "low")[r$SOILFERT],
		soil_color = c("black", "brown", "red", "grey")[r$SOILTYPE],
		land_form = c("gentle slope", "medium slope", "steep slope")[r$SOILSLPE],
		erosion_control = controls,
		land_prep_method = ifelse(r$mthdploug == 4 & r$OXPLWFREQ == 0, "none", ifelse(r$mintillge == 1, "minimum tillage", "conventional")),
		land_prep_traction = c("animal", "tractor", "manual", "none", "animal;tractor", "animal;manual", "manual;tractor", "animal;manual;tractor")[r$mthdploug],
		land_prep_times = as.integer(r$OXPLWFREQ),
		irrigated = r$IRRIGATION2 == 1,
		weeding_times = as.integer(r$WEEDFREQ),
		herbicide_used = r$herbicidused1 != 5,
		herbicide_product = c("glyphosate", "unknown", "acetochlor", "unknown", "none", "2,4-D", NA, "unknown", "fenoxaprop-p-ethyl")[r$herbicidused1],
		insecticide_used = r$AMTPEST > 0,
		fertilizer_used = (r$AMTUREA + r$AMTDAP) > 0,
		fertilizer_type = ifelse(r$AMTUREA > 0, ifelse(r$AMTDAP > 0, "DAP;urea", "urea"), ifelse(r$AMTDAP > 0, "DAP", "none")),
		fertilizer_amount = (r$AMTUREA + r$AMTDAP) / r$PLOTSIZEHA,
		N_fertilizer = (0.46 * r$AMTUREA + 0.18 * r$AMTDAP) / r$PLOTSIZEHA,
		P_fertilizer = 0.201 * r$AMTDAP / r$PLOTSIZEHA,
		K_fertilizer = 0 * r$AMTUREA,
		OM_used = r$modmanapp != 4 | r$usedcompst == 1,
		OM_type = ifelse(r$modmanapp != 4, ifelse(r$usedcompst == 1, "animal dung;compost", "animal dung"), ifelse(r$usedcompst == 1, "compost", "none")),
		OM_amount = ifelse(r$modmanapp == 4 & r$usedcompst == 0, 0, ifelse(r$usedcompst == 1 | r$OWNMANR == 0, NA, r$OWNMANR / r$PLOTSIZEHA)),
		stress = stresses,
		plot_labour_hh = ifelse(no_family, NA, rowSums(r[, family], na.rm=TRUE)),
		plot_labour_hired = ifelse(no_hired, NA, rowSums(r[, hired], na.rm=TRUE))
	)
	i <- which(p$fertilizer_amount > 1000)
	p[i, c("fertilizer_amount", "N_fertilizer", "P_fertilizer")] <- NA
	p$OM_amount[which(p$OM_amount > 100000)] <- NA
	p$plot_labour_hh[which(p$plot_labour_hh > 365)] <- NA
	p$plot_labour_hired[which(p$plot_labour_hired > 365)] <- NA

	# up to three crops on a plot
	x <- lapply(1:3, function(i) data.frame(p,
		code = r[[paste0("CROPGRWN", i)]],
		other = r[[paste0("othCROPGRWN", i)]],
		variety_code = r[[paste0("CROPVAR", i)]],
		variety_other = r[[paste0("othCROPVAR", i)]],
		share = r[[paste0("AREASHARE", i)]],
		dry = r[[paste0("AMTDRY", i)]],
		fresh = r[[paste0("AMTFRESH", i)]],
		seed_own = r[[paste0("AMTOWNSEED", i)]],
		seed_bought = r[[paste0("boughseed", i)]],
		source = r[[paste0("MNSRCSEED", i)]]
	))
	x <- do.call(rbind, x)
	x$crop <- crops$crop[match(x$code, crops$code)]
	i <- which(x$code == 100)
	x$crop[i] <- other_crops[tolower(trimws(x$other[i]))]
	x <- x[!is.na(x$crop), ]

	key <- c("hhid", "plot_id", "season")
	mixed <- split(x$crop, do.call(paste, x[key]))
	x$intercrops <- mapply(function(all, crop) paste(sort(setdiff(all, crop)), collapse=";"), mixed[do.call(paste, x[key])], x$crop)
	x$intercrops[x$intercrops == ""] <- ifelse(x$intercropped[x$intercrops == ""], NA, "none")

	## yield
	cereals <- c("maize", "teff", "wheat", "barley", "sorghum", "finger millet", "pearl millet", "rice", "oats")
	legumes_oilseeds <- c("common bean", "soybean", "pigeon pea", "groundnut", "faba bean", "lentil", "grass pea", "chickpea", "pea", "niger", "sunflower", "sesame", "linseed", "rapeseed", "lupin", "cowpea")
	x$share[is.na(x$share) & !x$intercropped] <- 100
	x$area <- x$field_size * ifelse(x$share > 0, x$share, NA) / 100
	x$yield <- rowSums(x[, c("dry", "fresh")], na.rm=TRUE) / x$area
	maxyield <- ifelse(x$crop %in% cereals, 15000, ifelse(x$crop %in% legumes_oilseeds, 5000, 60000))
	x$yield[which(x$yield < 10 | x$yield > maxyield | x$crop %in% c("enset", "eucalyptus", "bamboo"))] <- NA
	x$yield_isfresh <- TRUE
	x$yield_part <- ifelse(x$crop %in% cereals, "grain", ifelse(x$crop %in% c(legumes_oilseeds, "coffee"), "seed", "fruit"))
	x$yield_part[x$crop %in% c("cassava", "sweetpotato", "carrot")] <- "roots"
	x$yield_part[x$crop == "potato"] <- "tubers"
	x$yield_part[x$crop %in% c("onion", "garlic")] <- "bulbs"
	x$yield_part[x$crop %in% c("ginger", "enset")] <- "rhizome"
	x$yield_part[x$crop %in% c("cabbage", "kale", "khat", "gesho")] <- "leaves"
	x$yield_part[x$crop %in% c("sugarcane", "bamboo")] <- "stems"
	x$yield_part[x$crop == "eucalyptus"] <- "wood"

	## seed
	seed <- rowSums(x[, c("seed_own", "seed_bought")], na.rm=TRUE)
	x$seed_rate <- ifelse(seed > 0 & x$crop %in% c(cereals, legumes_oilseeds), seed / x$area, NA)
	x$seed_rate[which(x$seed_rate > 250)] <- NA
	x$seed_source <- c("own production", "government", "trader", "seed company", "gift from family or neighbour", "other farmer", "local market", "on-farm trial", "demonstration plot",
		"cooperative", "local seed producer", "NGO", "research centre", "agro-dealer", "other farmer", "other")[x$source]
	
	## varieties
	v <- names(varieties)[match(x$variety_code, varieties)]
	x$variety_type <- ifelse(grepl("^local", tolower(v)), "local", ifelse(grepl("^improved|^hybrid", tolower(v)), "improved", NA))
	# the name can be given for the codes "improved" and "local"
	i <- is.na(v) | x$variety_code %in% 91:92
	v[i] <- trimws(x$variety_other[i])
	low <- tolower(v)
	v[grepl("^local|^loack|^improved|^other|^hybrid|don|unk|^none|^-|^0$|^[0-9]$|missing|not appl|its name|^maize$|^home|^homestead|^red$|^white$|^75$", low)] <- NA
	v <- gsub(" ?\\(? ?local ?\\)?$", "", v, ignore.case=TRUE)
	low <- tolower(v)
	v[grepl("^li[m]+[uio]$|^lemu$|^limmu$|^imu$|and limu", low)] <- "Limu"
	v[grepl("^s[h]?one$", low)] <- "Shone"
	v[grepl("^bel[eo]?sa|^belsa|^beles", low)] <- "Belesa-95"
	v[grepl("^mar[eu]?ta$|^matrha$", low)] <- "Marta"
	v[grepl("^bur[r]?e$", low)] <- "Burre"
	v[grepl("^jiru$|^jeru$", low)] <- "Jiru"
	v[grepl("^shal[l]?[ae]$", low)] <- "Shala"
	v[grepl("^man.*p[u]?t[e]?r$|^maniup|^manipu", low)] <- "Manipter"
	v[grepl("^yakabab", low)] <- "Yakabab"
	v[grepl("^bh[ -]?661$|^661$", low)] <- "BH-661"
	v[grepl("^bh[ -]?540$", low)] <- "BH-540"
	v[grepl("^sa?[e]?f[f]?i$|^sefe$", low)] <- "Safi"
	v[grepl("^raya$", low)] <- "Raya"
	v[grepl("^hawass?a$|^awasa$|^awasa /", low)] <- "Hawassa"
	v[grepl("^mis[h]?[ei]ga?[n]|^mishigani|^michigani|^bichigani|^mesegane", low)] <- "Michigani"
	i <- grepl("^[A-Z ]+$", v)
	v[i] <- paste0(substr(v[i], 1, 1), tolower(substr(v[i], 2, 100)))
	v[v == ""] <- NA
	x$variety <- v

	x <- x[, !(names(x) %in% c("code", "other", "variety_code", "variety_other", "share", "dry", "fresh", "seed_own", "seed_bought", "source", "area"))]

	## prices, birr per kg
	price <- as.data.frame(haven::zap_labels(r_price[, c("HHLDID", "crop", "qtysold", "price")]))
	price$crop <- crops$crop[match(price$crop, crops$code)]
	# some prices of grain are for 100 kg; eucalyptus, enset and sugarcane are not sold by weight
	price <- price[which(price$price > 0 & price$price <= ifelse(price$crop %in% c(cereals, legumes_oilseeds), 60, 500) & price$qtysold > 0 & !(price$crop %in% c("eucalyptus", "enset", "sugarcane"))), ]
	price <- data.frame(hhid=as.character(price$HHLDID), crop=price$crop, quantity=price$qtysold, value=price$qtysold * price$price)
	price <- aggregate(price[, c("quantity", "value")], price[, c("hhid", "crop")], sum)
	price <- data.frame(price[, c("hhid", "crop")], crop_price=price$value / price$quantity, currency="ETB")

	## household
	r_hh <- as.data.frame(haven::zap_labels(r_hh))
	hh <- data.frame(
		hhid = as.character(r_hh$HHLDID),
		country = "Ethiopia",
		is_survey = TRUE,
		on_farm = TRUE,
		planting_date = "2014",
		hh_size = r_hh$MALE_15ORMORE + r_hh$FEM_15ORMORE + r_hh$CHILDREN,
		education_years = ifelse(r_hh$hhheducation > 30, NA, r_hh$hhheducation)
	)
	hh$trial_id <- hh$hhid

	loc <- unique(data.frame(
		hhid = as.character(r_loc$HOUSEHOLD_ID),
		district = as.integer(r_loc$HI3),
		location = names(attr(r_loc$HI4, "labels"))[match(r_loc$HI4, attr(r_loc$HI4, "labels"))]
	))
	loc$location[loc$location == "Name of new PA"] <- NA
	districts <- data.frame(
		district = 1:9,
		adm1 = c("Oromia", "Oromia", "Oromia", "SNNP", "SNNP", "SNNP", "Oromia", "Oromia", "Benishangul-Gumuz"),
		adm2 = c("East Wellega", "West Shewa", "West Arsi", "Hadiya", "Gurage", "Sidama", "East Shewa", "East Shewa", "Metekel"),
		adm3 = c("Gobu Seyo", "Bako Tibe", "Shalla", "Misraq Badawacho", "Meskan", "Hawassa Zuria", "Dugda", "Adami Tulu Jido Kombolcha", "Pawe"),
		longitude = c(36.99, 37.10, 38.40, 37.95, 38.40, 38.40, 38.80, 38.70, 36.41),
		latitude = c(9.12, 9.08, 7.25, 7.13, 8.10, 7.02, 8.13, 7.85, 11.31),
		geo_from_source = FALSE,
		geo_source = "LLM memory",
		geo_uncertainty = 20000
	)
	loc <- merge(loc, districts, by="district", all.x=TRUE)
	loc$district <- NULL

	d <- merge(x, hh, by="hhid", all.x=TRUE)
	d <- merge(d, loc, by="hhid", all.x=TRUE)
	d <- merge(d, price, by=c("hhid", "crop"), all.x=TRUE)

	## livestock
	animals <- c(rep("cattle", 6), "goat;sheep", "pig", "donkey", "horse", "mule", "poultry", "bee")
	r_animal <- as.data.frame(haven::zap_labels(r_animal))
	long <- data.frame(hhid=as.character(r_animal$HHLDID), animal=animals[r_animal$livstype], heads=r_animal$totnumber)
	# the answers of the main respondent; no bee hives
	long <- long[which(r_animal$RESPONDENT_ID == 1 & long$heads > 0 & long$animal != "bee" & long$hhid %in% d$hhid), ]
	long <- aggregate(long[, "heads", drop=FALSE], long[, c("hhid", "animal")], sum)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
