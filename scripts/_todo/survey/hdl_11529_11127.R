# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# erosion_control: structures to control erosion on the plot (as in the TAMASA surveys, hdl:11529/10548039)

carob_script <- function(path) {

"
Pathways to sustainable intensification in Eastern and Southern Africa - Mozambique 2015

The Adoption Pathways project was part of a portfolio of projects that has contributed to the broader theme of sustainable intensification research led by the International Maize and Wheat Improvement Center (CIMMYT) and made possible by the contribution of several teams from national and international research groups brought together by funding from the Australian Centre for International Agricultural Research (ACIAR). The project was undertaken in the five Eastern and Southern African countries of Ethiopia, Kenya, Malawi, Mozambique and Tanzania. This file is the Mozambique 2015 crop-production module.
"

issues <- "
	There is no information on location, not even the province or district.
	The unit of the plot harvest is not given. It is taken as kg: the median ratio with the household harvest in kg (Module 4) is 1.
	Only 38 percent of the household harvests are within 5 percent of Module 4.
	Urea is the only fertilizer in the data; it is not known if other fertilizers were used. P and K are NA.
	The codes for intercropping, crop residue and minimum tillage are reversed in the data (1 is no); this was corrected.
	Household 1 is used for the plots of several farms.
	Yam is labelled 'Yam /Mandubim' in the data; mandubim can also be groundnut.
"

notes <- "
	One record for each crop on a sub-plot in a season (long or short, 2014/15).
	Plots that are in the data twice were removed.
	hhid is the household code of the 2015/16 survey (HHID1).
	The plots with household code 1 have no hhid and no household data.
	The harvest is the dry harvest. For roots, vegetables and fruits it is the fresh and dry harvest.
	Yield is the harvest divided by the area of the sub-plot and the share of the crop in that area.
	Yield is NA if the share of an intercrop is not known or zero.
	Harvests of zero were set to NA.
	Yields below 10 kg/ha, and above 15 t/ha (cereals), 5 t/ha (legumes, oilseeds) and 60 t/ha (other crops), were set to NA.
	Seed rates are only given for grain crops. Rates above 250 kg/ha were set to NA.
	Fertilizer above 1000 and manure above 100000 kg/ha were set to NA.
	herbicide_used is TRUE if there was a cost, and NA if a product was named without a cost.
	insecticide_used is the use of pesticides other than herbicides.
	Labour is in days for land preparation, weeding, harvesting and threshing on the sub-plot, for all its crops.
	Labour of more than 365 days was set to NA.
	The distance to the field was computed from walking minutes, at 5 km/h.
	Livestock data are only available for some households, in the long format (hhid, animal, heads).
	NOT PROCESSED: education (codes without labels), soil depth classes, costs, credit, assets, income, food, shocks, decision making.
	MISSING: moisture of the harvest, planting and harvest dates, age and sex of the household head.
"

	uri <- "hdl:11529/11127"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=4,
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
		carob_completion = 70
	)

	r_plot <- haven::read_sav(ff[grepl("^MODULE 3_MERGED_CROP", basename(ff))])
	r_hh <- haven::read_sav(ff[grepl("^MODULE 2A.*BLURRED 2.sav$", basename(ff))])
	r_price <- haven::read_dta(ff[grepl("^MODULE 4_UTILIZATION", basename(ff))])
	r_animal <- haven::read_dta(ff[grepl("^MODULE 5_LIVESTOCK", basename(ff))])

	varieties <- attr(r_plot$c112a, "labels")
	r <- as.data.frame(haven::zap_labels(r_plot))
	r[r == -99] <- NA
	# three plots are in the data twice
	r <- unique(r)
	# there is no green harvest for the second crop
	r$c158b <- NA

	crops <- data.frame(
		code = c(101:105, 202:207, 301:304, 401:402, 405:408, 501:506, 601:608, 613:614, 618:620, 622, 703:708),
		crop = c("maize", "common bean", "cowpea", "pigeon pea", "soybean", "rice", "wheat", "sorghum", "millet", "groundnut", "groundnut",
			"bambara groundnut", "mung bean", "groundnut", "groundnut", "cotton", "tobacco", "sunflower", "sesame", "chili pepper", "ginger",
			"cassava", "potato", "sweetpotato", "sweetpotato", "yam", "squash", "lettuce", "cabbage", "onion", "garlic", "bell pepper", "tomato", "kale", "carrot",
			"pea", "watermelon", "okra", "cabbage", "tomato", "pumpkin leaves", "banana", "lemon", "papaya", "orange", "avocado", "sugarcane")
	)

	# the stresses are combinations of these words
	words <- c(insects="pests", Disease="disease", WaterLogging="excess water", Drought="drought", Frost="frost", Hailstorm="hail", trampling="farm animals", Other="other")
	stress <- names(attr(r_plot$c156b, "labels"))[match(r$c156b, attr(r_plot$c156b, "labels"))]
	stress <- sapply(stress, function(i) paste(sort(words[sapply(names(words), grepl, i)]), collapse=";"))
	stress <- ifelse(r$c156a == 1, "none", ifelse(stress == "", NA, stress))

	family <- c("c138a_1", "c138b", "c138c_1", "c142a", "c142b", "c142c", "c146a", "c146b", "c146c", "c148a", "c148b")
	hired <- c("c139a_1", "c139b", "c143a", "c143b", "c147a", "c147b", "c149a", "c149b")
	area <- ifelse(r$c105 == 0, NA, r$c105)
	manure <- r$c128_1 + r$c129a_1

	p <- data.frame(
		hhid = as.character(r$HHID1),
		record = 1:nrow(r),
		plot_id = paste0(r$c102, "-", r$c103),
		season = c("long rains", "short rains")[r$c101],
		planting_date = c("2014", NA)[r$c101],
		farmland = r$area,
		field_size = area,
		field_distance = r$c106 / 60 * 5,
		land_tenure = c("owned", "rented in", "rented out", "borrowed in", "borrowed out", "other")[r$c107],
		land_ownedby = c("household head", "spouse", "head and spouse", "other household member", "other")[r$c108],
		intercropped = r$c110 == 0,
		previous_crop = crops$crop[match(r$c117a, crops$code)],
		residue_prevcrop_used = r$c120 == 0,
		previous_crop_residue_perc = ifelse(r$c120 == 1, 0, r$c121),
		soil_quality = c("good", "medium", "low")[r$c112],
		soil_color = c("black", "brown", "red", "grey")[r$c115],
		land_form = c("gentle slope", "medium slope", "steep slope")[r$c113],
		erosion_control = c("none", "terraces", NA, "grass strips", "trees", NA, "stone bunds")[r$c118a],
		land_prep_method = ifelse(r$c122b == 0, "minimum tillage", "conventional"),
		land_prep_traction = c("animal", "tractor", "manual")[r$c136],
		land_prep_times = as.integer(ifelse(r$c137 > 10 | r$c137 %% 1 > 0, NA, r$c137)),
		weeding_times = as.integer(r$c141_1),
		herbicide_used = ifelse(r$c123c > 0, TRUE, ifelse(r$c123a == 3, FALSE, NA)),
		insecticide_used = r$c124a > 0,
		fertilizer_used = ifelse(r$c125a > 0, TRUE, NA),
		fertilizer_type = ifelse(r$c125a > 0, "urea", NA),
		N_fertilizer = 0.46 * r$c125a / area,
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		OM_used = manure > 0,
		OM_type = ifelse(manure > 0, "animal dung", "none"),
		OM_amount = manure / area,
		stress = stress,
		plot_labour_hh = ifelse(is.na(r$c138b), NA, rowSums(r[, family], na.rm=TRUE)),
		plot_labour_hired = ifelse(is.na(r$c139a_1), NA, rowSums(r[, hired], na.rm=TRUE))
	)
	p$herbicide_product <- ifelse(p$herbicide_used, c("unknown", "oxyfluorfen", "unknown", "glyphosate")[r$c123a], "none")
	p$N_fertilizer[which(r$c125a / area > 1000)] <- NA
	p$OM_amount[which(p$OM_amount > 100000)] <- NA
	p$plot_labour_hh[which(p$plot_labour_hh > 365)] <- NA
	p$plot_labour_hired[which(p$plot_labour_hired > 365)] <- NA

	# up to three crops on a plot
	x <- lapply(c("a", "b", "c"), function(i) data.frame(p,
		code = r[[paste0("c111", i)]],
		variety_code = r[[paste0("c112", i)]],
		share = r[[paste0("c113", i)]],
		dry = r[[paste0("c159", i)]],
		fresh = r[[paste0("c158", i)]],
		seed_own = r[[paste0("c130", i, "_1")]],
		seed_bought = r[[paste0("c131", i, "_1")]],
		source = if (i == "a") r$c135a else NA
	))
	x <- do.call(rbind, x)
	x$crop <- crops$crop[match(x$code, crops$code)]
	x <- x[!is.na(x$crop), ]

	mixed <- split(x$crop, x$record)
	x$intercrops <- mapply(function(all, crop) paste(sort(setdiff(all, crop)), collapse=";"), mixed[as.character(x$record)], x$crop)
	x$intercrops[x$intercrops == ""] <- ifelse(x$intercropped[x$intercrops == ""], NA, "none")

	## yield
	cereals <- c("maize", "wheat", "sorghum", "millet", "rice")
	legumes_oilseeds <- c("common bean", "soybean", "pigeon pea", "groundnut", "cowpea", "pea", "sunflower", "sesame", "mung bean", "bambara groundnut")
	dry_crops <- c(cereals, legumes_oilseeds, "cotton", "tobacco")
	x$share[is.na(x$share) & !x$intercropped] <- 100
	x$area <- x$field_size * ifelse(x$share > 0, x$share, NA) / 100
	x$yield <- ifelse(x$crop %in% dry_crops, x$dry, rowSums(x[, c("dry", "fresh")], na.rm=TRUE)) / x$area
	maxyield <- ifelse(x$crop %in% cereals, 15000, ifelse(x$crop %in% c(legumes_oilseeds, "cotton"), 5000, 60000))
	x$yield[which(x$yield < 10 | x$yield > maxyield)] <- NA
	x$yield_isfresh <- TRUE
	x$yield_part <- ifelse(x$crop %in% cereals, "grain", ifelse(x$crop %in% c(legumes_oilseeds, "cotton"), "seed", "fruit"))
	x$yield_part[x$crop %in% c("cassava", "sweetpotato", "carrot")] <- "roots"
	x$yield_part[x$crop %in% c("potato", "yam")] <- "tubers"
	x$yield_part[x$crop %in% c("onion", "garlic")] <- "bulbs"
	x$yield_part[x$crop == "ginger"] <- "rhizome"
	x$yield_part[x$crop %in% c("cabbage", "kale", "lettuce", "tobacco", "pumpkin leaves")] <- "leaves"
	x$yield_part[x$crop == "sugarcane"] <- "stems"

	## seed
	seed <- rowSums(x[, c("seed_own", "seed_bought")], na.rm=TRUE)
	x$seed_rate <- ifelse(seed > 0 & x$crop %in% c(cereals, legumes_oilseeds), seed / x$area, NA)
	x$seed_rate[which(x$seed_rate > 250)] <- NA
	x$seed_source <- c("own production", "local seed producer", "NGO or government", "research centre", "government", "trader", "seed company", "gift from family or neighbour",
		"other farmer", "local market", "on-farm trial")[x$source]

	## varieties
	x$variety <- names(varieties)[match(x$variety_code, varieties)]
	x$variety_type <- ifelse(x$variety_code %in% 702, "local", ifelse(x$variety_code %in% 701, "improved", NA))
	x$variety[x$variety_code %in% 701:702] <- NA
	# damaged characters
	x$variety[x$variety_code %in% 119] <- "Mulucue"
	x$variety[x$variety_code %in% 407] <- "Bonus"

	x$trial_id <- x$hhid
	# this code was used for several farms
	x$hhid[x$hhid == "1"] <- NA

	x <- x[, !(names(x) %in% c("record", "code", "variety_code", "share", "dry", "fresh", "seed_own", "seed_bought", "source", "area"))]

	## prices, metical per kg
	price <- data.frame(
		hhid = as.character(r_price$HHID1),
		crop = crops$crop[match(r_price$crop, crops$code)],
		crop_price = as.numeric(r_price$c312),
		currency = "MZN"
	)
	price <- price[which(price$crop_price > 0 & price$hhid != "1" & !is.na(price$crop)), ]
	price <- aggregate(price[, "crop_price", drop=FALSE], price[, c("hhid", "crop", "currency")], mean)

	## household
	r_hh <- as.data.frame(haven::zap_labels(r_hh))
	hh <- data.frame(hhid=as.character(r_hh$HHID1), hh_size=r_hh$MALE_15ORMORE + r_hh$FEM_15ORMORE + r_hh$CHILDREN)
	hh <- hh[hh$hhid != "1", ]

	d <- merge(x, hh, by="hhid", all.x=TRUE)
	d <- merge(d, price, by=c("hhid", "crop"), all.x=TRUE)
	d$country <- "Mozambique"
	d$longitude <- d$latitude <- as.numeric(NA)
	d$geo_from_source <- FALSE
	d$is_survey <- TRUE
	d$on_farm <- TRUE

	## livestock
	animals <- c(rep("cattle", 6), "goat;sheep", "pig", "donkey", "horse", "mule", "chicken;duck", NA, "cattle")
	r_animal <- as.data.frame(haven::zap_labels(r_animal))
	long <- data.frame(hhid=as.character(r_animal$HHID1), type=r_animal$e101, animal=animals[r_animal$e101], heads=r_animal$e103)
	long <- long[which(long$heads > 0 & !is.na(long$animal) & long$hhid %in% d$hhid), ]
	# some households have the answers of two respondents
	long <- aggregate(long[, "heads", drop=FALSE], long[, c("hhid", "type", "animal")], max)
	long <- aggregate(long[, "heads", drop=FALSE], long[, c("hhid", "animal")], sum)

	d <- unique(d)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
