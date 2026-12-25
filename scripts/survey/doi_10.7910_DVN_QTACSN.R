# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# slope_class: slope of the plot as a class (checked: land_slope is in degrees) (as in doi_10.7910_DVN_CBYBOU)
# soil_conservation: soil conservation practices used on the plot (as in doi_10.7910_DVN_H6RWOO)
# crop_manager: person(s) that manage the plot (as in doi_10.25502_6W1Q-XJ07_D)
# irrigated_crops: crops that were grown with irrigation on the same plot in the same year (checked: irrigated is for the crop of the record)
# residue_left_perc: percentage of the residue of this crop that is left on the field (as in doi_10.7910_DVN_HE6CEM)
# residue_use: what the residue of the crop that is not left on the field is used for (as in doi_10.25502_6W1Q-XJ07_D)
# land_certificate: does the household have a certificate for this plot? (checked: land_tenure)
# farming_years: number of years that the farmer has been farming (as in doi_10.7910_DVN_HE6CEM)
# farmer_group: is the household a member of a farmer or community group? (as in doi_10.7910_DVN_HE6CEM)
# extension_access: did the household receive agricultural extension services in the past year? (as in doi_10.7910_DVN_HE6CEM)
# labour_source: source of farm labour (as in doi_10.25502_wcbr-ck09_d)
# offfarm_worker: does a household member work for others to get income? (as in doi_10.25502_14m8-cs44_d)
# hh_assets: goods owned by the household (as in doi_10.25502_ckxj-2t51_d)
# heads_sold: number of animals sold in the past year (long table) (as in doi_10.7910_DVN_HE6CEM)
# animal_price: price of an animal when sold (currency per head) (long table) (as in doi_10.7910_DVN_HE6CEM)

## NEW VALUES
# animal: ox, cow, calf (as in hdl_11529_10548214)
# crop: cordia (Cordia africana; "wanza"), a timber tree

carob_script <- function(path) {

"
An integrated approach for understanding the factors that facilitate or constrain the adoption of soil carbon enhancing practices in East Africa, Kenya and Ethiopia.

The survey data on soil carbon enhancing practices in Ethiopia is systematically organized in Microsoft Excel tables. The data entails general household characteristics, plot characteristics, crops grown, yield, practices implemented, inputs, livestock ownership, social capital, access to credit, access to extension services.

The survey was carried out in two watersheds, Yiser and Azugashube, covering 379 randomly sampled households (161 in Yiser and 218 in Azugashube) in mixed crop-livestock systems of Ethiopia.
"

issues <- "
	field_size is 0.0001 to 0.01 ha for 62 records, nearly all in Azugashube. These look 100 times too small, but that is not certain.
	field_size is kept as reported for these; yield is NA, and so are the fertilizer and manure rates and cropland_used of the household.
	There is no plot for the fertilizer and manure use. The amounts per ha are the mean for all crops of the household.
	The grades of NPS and NPSB are not reported: N_fertilizer and P_fertilizer are NA.
	The local units of manure (e.g. kerchat, madaberia) have no known weight: OM_amount is NA for these.
	'Pepers' in Yiser is taken to be chili pepper (also called berebere). It is not clear if the harvest is dry or fresh.
	The abstract has 161 households in Yiser and 218 in Azugashube. It is the opposite in the data and in the data paper.
"

notes <- "
	One record for each household, plot and crop. The data are for the production year 2017 (2009/10 in Ethiopia).
	Data paper: Nguru et al. 2020, doi:10.1038/s41597-020-0431-9.
	HE6CEM is the Kenya survey of the same project; it has other households.
	Watersheds: Yiser (Yesir) is in Bure; Azugashube (Azuga-Suba) is in Angacha (Anigacha in GADM), according to the data paper.
	The coordinates that were used for Yiser (38.7435, 9.03765) are in Addis Ababa. These were replaced with those of Bure town.
	interview_date set to NA for 5 households with a date in January 2015; the others are from September and October 2018.
	yield set to NA if above 15000 (cereals, pepper), 8000 (pulses) or 60000 kg/ha (potato).
	These have a harvest (kg) of: maize 1000, 1600, 3000, 1800, 3600; wheat 4000, 8000; barley 4000; chickpea 3300; faba bean 500; potato 20000; pepper 10000 to 60000 (13 plots).
	field_size of 67 ha (enset, no harvest) set to NA.
	fertilizer amounts set to NA for 3 households with 10200, 16300 and 45350 kg (9 to 19 t/ha).
	fertilizer_price: from quintal (100 kg) or madaberia (bag of 50 kg, from the price and the amount in kg). NA if below 5 or above 25 ETB/kg (total cost).
	crop_amount_sold and crop_price: only if sold in quintal or kg. For the household, not for the plot.
	crop_amount_sold is NA if it is more than 1.1 times the harvest. Prices that are more than 4 times above or below the median of the crop were set to NA.
	irrigated is TRUE if the crop is listed as irrigated on that plot.
	One household (6 records) is not in the main table and has no location; it was removed.
	fertilizer_used is TRUE for some households that answered 'no', because they have amounts in the fertilizer table.
	3000 sheep and goats for one household set to NA. The heads of bees are the number of hives.
	sex and age are for the household head. education and education_years are for the household head in the member table.
	market_timeto and field_distance are in minutes of walking. market_timeto is for the nearest rural market.
	Not processed: crop rotation as a practice, area and years of practices, rent, purpose of practices, other plots without crops.
	Not processed: loans, type of extension, type of group, group fees, other household members, distances to roads and clinics, price of manure.
	Not processed: electricity is the walking time to the nearest electricity, not if the household has it.
"

	uri <- "doi:10.7910/DVN/QTACSN"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIAT;HARAU",
		publication = "doi:10.1038/s41597-020-0431-9",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-03-11",
		carob_effort = NA,
		carob_completion = 85,
		carob_LLM = "Claude Opus 5.6"
	)

	r1 <- carobiner::read.dta(ff[grepl("Main File.dta$", ff)])
	r2 <- carobiner::read.dta(ff[grepl("Crops and Land Info.dta$", ff)])
	r3 <- carobiner::read.dta(ff[grepl("Fertility.dta$", ff)])
	r4 <- carobiner::read.dta(ff[grepl("Livestock.dta$", ff)])
	r5 <- carobiner::read.dta(ff[grepl("Sale of Crops.dta$", ff)])
	r6 <- carobiner::read.dta(ff[grepl("Soil Carbon Practices.dta$", ff)])
	r7 <- carobiner::read.dta(ff[grepl("Demographic Information.dta$", ff)])
	r8 <- carobiner::read.dta(ff[grepl("Fertlizer Usage.dta$", ff)])

	oldcrops <- c("Bananas", "Barley (Gebis)", "Beet Root (Key Sir)", "Berebere", "Pepers", "Paper", "Cabbage (Tikil Gomen)", "Local Cabbage (Gomen)", "Chick Peas (Shimbra)", "Field Peas (Ater)", "Fruit tree", "Other fruits", "Garlic (Nech Shinkurt)", "Girar", "Wanza", "Haricot Bean (Boloke)", "Horse Beans (Bakela)", "Linseed (Telba)", "Maize (Bekolo)", "Millet (Dagussa)", "Onions (Key Shinkurt)", "Potatoes", "Sinar", "Sorghum (Mashila)", "Spinach (Quosta)", "Sunflower (Suf)", "Susbania", "Wheat (Durrah, Sinde )", "Lettuce (Selata)", "Sweet Potato", "Others", "Other", "Fallow", "Other cereal", "Other cereals", "Other pulses or oils", "Nueg /Nigger seed/", "Grassland", "Other trees")
	newcrops <- c("banana", "barley", "beetroot", "chili pepper", "chili pepper", "chili pepper", "cabbage", "abyssinian cabbage", "chickpea", "pea", "fruit", "fruit", "garlic", "acacia", "cordia", "common bean", "faba bean", "flax", "maize", "finger millet", "onion", "potato", "oats", "sorghum", "spinach", "sunflower", "sesbania", "wheat", "lettuce", "sweetpotato", "unknown", "unknown", "none", "cereal", "cereal", "unknown", "noug", "pasture", "unknown")

	## crops and plots
	irr <- as.matrix(r2[, paste0("irr_c", 1:7)])
	irr <- apply(irr, 2, \(x) tolower(carobiner::replace_values(trimws(x), oldcrops, newcrops, must_have = FALSE)))
	irr[irr == "none" | irr == ""] <- NA
	d1 <- data.frame(
		hhid = r2$PARENTKEY,
		plot_id = as.character(r2$plot_id7),
		crop = tolower(carobiner::replace_values(trimws(as.character(r2$crops_id)), oldcrops, newcrops, must_have = FALSE)),
		field_size = r2$landsizeHa,
		harvest = r2$QuantityHarvested,
		irrigated_crops = apply(irr, 1, \(x) paste(unique(x[!is.na(x)]), collapse = ";")),
		previous_crop = tolower(carobiner::replace_values(trimws(as.character(r2$prev_c)), oldcrops, newcrops, must_have = FALSE)),
		years_fallow = r2$fallow1,
		residue_left_perc = r2$proportion1,
		residue_use = apply(as.matrix(r2[, paste0("residue1", 1:4)]), 1, \(x) paste(tolower(x[!is.na(x) & x != "" & !(x %in% c("7", "8"))]), collapse = ";")),
		soil_texture = gsub("sandy", "sand", tolower(r2$soil)),
		slope_class = ifelse(r2$slope == "Plain", "flat", "sloping"),
		field_distance = r2$distance,
		soil_constraint = ifelse(r2$erosion_prob == "Yes", "erosion", "none"),
		land_tenure = tolower(r2$tenure),
		land_certificate = r2$certificate == "Yes",
		crop_manager = tolower(r2$manage)
	)
	d1$crop[is.na(d1$crop)] <- "unknown"
	d1$irrigated <- rowSums(irr == d1$crop, na.rm = TRUE) > 0
	d1$irrigated_crops[d1$irrigated_crops == ""] <- "none"
	d1$residue_use[d1$residue_use == ""] <- NA
	# not possible, see issues
	d1$field_size[d1$field_size > 60] <- NA
	# do not use the size of very small plots
	area <- ifelse(d1$field_size <= 0.01, NA, d1$field_size)

	d1$yield <- d1$harvest / area
	cereals <- c("maize", "wheat", "barley", "teff", "sorghum", "finger millet", "oats")
	pulses <- c("chickpea", "pea", "faba bean", "common bean")
	bad <- (d1$crop %in% c(cereals, "chili pepper") & d1$yield > 15000) | (d1$crop %in% pulses & d1$yield > 8000) | (d1$crop == "potato" & d1$yield > 60000)
	d1$yield[bad] <- NA

	## soil fertility by plot
	d2 <- data.frame(
		hhid = r3$PARENT_KEY,
		plot_id = as.character(r3$plot_id21),
		soil_quality = ifelse(r3$plot_fertile == "Yes", "fertile", "not fertile")
	)
	# the same plot was entered twice for a few households
	d2 <- d2[!is.na(d2$plot_id), ]
	i <- paste(d2$hhid, d2$plot_id)
	d2 <- d2[!(i %in% i[duplicated(i)]), ]
	d1 <- merge(d1, d2, by = c("hhid", "plot_id"), all.x = TRUE)

	## practices by plot
	p <- lapply(paste0("prac_plots", 1:10), \(i) data.frame(hhid = r6$PARENT_KEY, plot_id = gsub("Plot ID ", "", r6[[i]]), practice = as.character(r6$practices_id)))
	p <- unique(do.call(rbind, p))
	p <- p[!is.na(p$plot_id) & p$plot_id != "", ]
	i <- paste(d1$hhid, d1$plot_id)
	mintil <- i %in% with(p[p$practice == "Minimum or zero tillage", ], paste(hhid, plot_id))
	ridge <- i %in% with(p[p$practice == "Ridging and ridge tying", ], paste(hhid, plot_id))
	d1$land_prep_method <- ifelse(mintil, "minimum tillage", ifelse(ridge, "tied ridges", NA))

	p <- p[!(p$practice %in% c("Minimum or zero tillage", "Ridging and ridge tying", "Crop rotation", "Manuring", "Other")), ]
	p$practice <- tolower(p$practice)
	p$practice <- carobiner::replace_values(p$practice, c("fayna juu- terrace", "allay cropping (e.g. susbania)"), c("fanya juu terrace", "alley cropping"), must_have = FALSE)
	p <- aggregate(list(soil_conservation = p$practice), p[, c("hhid", "plot_id")], \(x) paste(sort(unique(x)), collapse = ";"))
	d1 <- merge(d1, p, by = c("hhid", "plot_id"), all.x = TRUE)

	## sales by household and crop
	kg <- c(Quintal = 100, Kilograms = 1)[as.character(r5$unit_c)]
	d3 <- data.frame(
		hhid = r5$PARENT_KEY,
		crop = tolower(carobiner::replace_values(trimws(as.character(r5$c_id)), oldcrops, newcrops, must_have = FALSE)),
		crop_amount_sold = r5$c_sold * kg,
		crop_price = r5$c_price / kg
	)
	d3 <- d3[!is.na(d3$crop) & !is.na(d3$crop_amount_sold) & d3$crop_amount_sold > 0, ]
	i <- paste(d3$hhid, d3$crop)
	d3 <- d3[!(i %in% i[duplicated(i)]), ]
	d3 <- merge(d3, aggregate(d1["harvest"], d1[, c("hhid", "crop")], sum), by = c("hhid", "crop"), all.x = TRUE)
	d3$crop_amount_sold[which(d3$crop_amount_sold > 1.1 * d3$harvest)] <- NA
	mprice <- ave(d3$crop_price, d3$crop, FUN = \(x) median(x, na.rm = TRUE))
	d3$crop_price[d3$crop_price > 4 * mprice | d3$crop_price < mprice / 4 | d3$crop_price == 0] <- NA
	d3$harvest <- NULL

	## households
	assets <- c(tv = "tv", radio = "radio", sofa_set = "sofa set", mobile = "mobile phone", motor_pump = "motor pump", horse_cart = "horse cart", motor_cycle = "motorcycle")
	d4 <- data.frame(
		hhid = r1$KEY,
		interview_date = as.character(r1$today),
		site = as.character(r1$SOC_sites),
		location = as.character(r1$KA),
		sex = tolower(r1$gender),
		age = r1$hh_age,
		farming_years = r1$farming_yrs,
		hh_size = r1$hh_members,
		n_fields = as.integer(r1$plot_sn),
		housing_quality = ifelse(r1$iron_sheet == "Yes", "corrugated iron sheet", "no corrugated iron sheet"),
		sanitation = ifelse(r1$toilet > 0, "toilet", "no toilet"),
		hh_assets = apply(r1[, names(assets)] > 0, 1, \(x) paste(assets[which(x)], collapse = ";")),
		market_timeto = r1$r_market,
		credit_access = r1$credit == "Yes",
		extension_access = r1$extension == "Yes",
		farmer_group = r1$farm_org == "Yes",
		labour_source = tolower(r1$labour2),
		hired_labour = grepl("hired", tolower(r1$labour2)),
		offfarm_worker = r1$hh_work == "Yes",
		fertilizer_used = r1$fert_use == "Yes",
		OM_used = r1$manure_use == "Yes",
		# 7 is kg and 8 is quintal
		OM_kg = r1$qty_manure * ifelse(r1$manure_unit == 7, 1, ifelse(r1$manure_unit == 8, 100, NA))
	)
	d4$interview_date[d4$interview_date < "2018-01-01"] <- NA
	d4$hh_assets[d4$hh_assets == ""] <- "none"
	d4$OM_kg[!d4$OM_used] <- 0
	d4$OM_type <- ifelse(d4$OM_used, "farmyard manure", "none")

	## household head; if there is more than one, use the one with the age in the main table
	d5 <- data.frame(
		hhid = r7$PARENT_KEY,
		head_age = r7$age,
		civil_status = gsub("widow$", "widowed", gsub("not_together", "separated", tolower(r7$marital))),
		education = gsub("informal educ.", "informal education", tolower(r7$education), fixed = TRUE),
		education_years = ifelse(r7$education == "Formal schooling", r7$grade, ifelse(r7$education == "Illiterate", 0, NA))
	)
	d5 <- d5[r7$relationship %in% "Head", ]
	d5 <- merge(d5, d4[, c("hhid", "age")], by = "hhid")
	d5 <- d5[order(d5$hhid, abs(d5$head_age - d5$age)), ]
	d5 <- d5[!duplicated(d5$hhid), ]
	d5$head_age <- d5$age <- NULL

	## fertilizer by household
	ftype <- gsub("Lime", "lime", gsub("Urea", "urea", as.character(r8$fertilizer_id)))
	f <- data.frame(
		hhid = r8$PARENT_KEY,
		fertilizer_type = ftype,
		kg = ifelse(ftype == "lime", 0, r8$fert_quantity),
		lime = ifelse(ftype == "lime", r8$fert_quantity, 0),
		N = r8$fert_quantity * c(urea = 0.46, DAP = 0.18, lime = 0, NPS = NA, NPSB = NA)[ftype],
		P = r8$fert_quantity * c(urea = 0, DAP = 0.201, lime = 0, NPS = NA, NPSB = NA)[ftype],
		fertilizer_price = r8$fert_price / c(Quintal = 100, Madaberia = 50)[as.character(r8$unit_fert)]
	)
	f$fertilizer_price[f$fertilizer_price < 5 | f$fertilizer_price > 25] <- NA
	d6 <- aggregate(f[, c("kg", "lime", "N", "P")], f["hhid"], sum)
	d6 <- merge(d6, aggregate(f["fertilizer_type"], f["hhid"], \(x) paste(sort(unique(x)), collapse = ";")), by = "hhid")
	d6 <- merge(d6, aggregate(f["fertilizer_price"], f["hhid"], \(x) if (all(is.na(x))) NA else mean(x, na.rm = TRUE)), by = "hhid")
	d6[which(d6$kg > 10000), c("kg", "N", "P")] <- NA

	d4 <- merge(d4, d5, by = "hhid", all.x = TRUE)
	d4 <- merge(d4, d6, by = "hhid", all.x = TRUE)
	i <- which(!d4$fertilizer_used & is.na(d4$fertilizer_type))
	d4$fertilizer_type[i] <- "none"
	d4[i, c("kg", "lime", "N", "P")] <- 0
	d4$fertilizer_used[!is.na(d4$kg) & d4$kg > 0] <- TRUE
	# NA if the area of one of the plots is not known
	d4 <- merge(d4, aggregate(list(cropland_used = area), d1["hhid"], sum), by = "hhid", all.x = TRUE)
	d4$fertilizer_amount <- d4$kg / d4$cropland_used
	d4$N_fertilizer <- d4$N / d4$cropland_used
	d4$P_fertilizer <- d4$P / d4$cropland_used
	d4$K_fertilizer <- ifelse(is.na(d4$N_fertilizer), NA, 0)
	d4$lime <- d4$lime / d4$cropland_used
	d4$OM_amount <- d4$OM_kg / d4$cropland_used
	d4$kg <- d4$N <- d4$P <- d4$OM_kg <- NULL

	d <- merge(d1, d3, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all = TRUE)
	d$harvest <- NULL
	# household that is not in the main table
	d <- d[!is.na(d$site), ]

	yiser <- d$site == "Yiser"
	d$country <- "Ethiopia"
	d$adm1 <- ifelse(yiser, "Amhara", "Southern Nations, Nationalities")
	d$adm2 <- ifelse(yiser, "Mirab Gojjam", "Kembata Tembaro")
	d$adm3 <- ifelse(yiser, "Bure", "Anigacha")
	d$longitude <- ifelse(yiser, 37.0667, 37.6687)
	d$latitude <- ifelse(yiser, 10.7, 7.29053)
	d$geo_source <- ifelse(yiser, "GeoNames, Bure town", "source not recorded")
	d$geo_uncertainty <- 20000
	d$geo_from_source <- FALSE

	parts <- c(`abyssinian cabbage` = "leaves", acacia = "wood", banana = "fruit", beetroot = "roots", cabbage = "leaves", carrot = "roots", `chili pepper` = "fruit", cordia = "wood", enset = "rhizome", eucalyptus = "wood", flax = "seed", fruit = "fruit", garlic = "bulbs", gesho = "leaves", lemon = "fruit", mango = "fruit", onion = "bulbs", orange = "fruit", papaya = "fruit", potato = "tubers", sesbania = "aboveground biomass", spinach = "leaves", sunflower = "seed", tomato = "fruit")
	d$yield_part <- as.vector(parts[d$crop])
	d$yield_part[d$crop %in% cereals] <- "grain"
	d$yield_part[d$crop %in% pulses] <- "seed"
	d$yield_isfresh <- TRUE

	d$currency <- "ETB"
	d$planting_date <- "2017"
	d$survey_year <- 2018L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# each watershed was sampled separately
	d$trial_id <- d$site

	## livestock
	long <- data.frame(
		hhid = r4$PARENT_KEY,
		animal = carobiner::replace_values(as.character(r4$livestock_id), c("Bull/Ox", "Cows/Heifer", "Calves", "Donkey", "Sheep/Goat", "Beehives", "Horse/Mule"), c("ox", "cow", "calf", "donkey", "sheep;goat", "bee", "horse;mule")),
		heads = r4$stock_num,
		heads_sold = r4$stock_sale,
		animal_price = ifelse(r4$stock_sale > 0 & r4$revenue > 0, r4$revenue / r4$stock_sale, NA)
	)
	long$heads[long$heads > 1000] <- NA
	long <- long[long$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
