# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# erosion_control: structures to control erosion on the plot (as in the earlier surveys)

carob_script <- function(path) {

"
TAMASA Tanzania Agronomy Panel Survey (APS) 2016

Detailed farm household survey covering 607 households across 3 sentinel sites
in Tanzania (Karatu/Arumeru in Arusha, Nkasi in Rukwa). Covers crop harvest
quantities for main and short seasons across 36+ crop types, fertilizer use,
labor inputs, livestock, seed sources, and household demographics. Part of the
BMGF-funded Taking Maize Agronomy to Scale in Africa (TAMASA) project.
GPS from linked dataset hdl:11529/10548230.
"

issues <- "
	The crops of a plot have no plot number. The records of the plots and the records of the crops by plot are two lists that were filled for each 
	household in the same order. The k-th list of crops of a household is used with its k-th plot. This is the order of the forms and not a key; 
	for 1592 of the 1612 plots the plot number is the same as the position. Three households with a different number of plots in the two lists are not used for yield.
	Before, the plot was looked up with the number of the household, so that field sizes and yields were from other plots (maize yields up to 741 t/ha).
	The harvest is in local units. The weights of a debe, bunch, bale and bucket are estimates by crop. A debe (tin of 20 litres) of maize is 18.5 kg (18 to 19 kg in the literature; 20 kg was used before); 
	the values for the other crops agree with their bulk density but no source with measured weights was found. No source was found for a bunch of bananas (15 kg; 44 records) or a bale (7 records).
	A crop that uses 'less than a quarter' of a plot is given one eighth of the plot.
	Yields above 15 t/ha for cereals, 5 t/ha for legumes and oilseeds and 60 t/ha for other crops were set to NA (3 values); such values come from very small plots or from wrong units.
	bc_crop is the border crop. It was used as the previous crop; this was removed.
	manure_bin is 'did you produce manure' (livestock products). It was used for OM_used; this was removed.
	The expenses for fertilizer, manure and seed are in TSh for the farm, not per ha; they were removed (fertilizer_cost, OM_cost, seed_cost).
	Fertilizer amounts are for the focal plot. They were divided by the area of the farm, and the N of chicken manure was counted as fertilizer; 
	they are now divided by the area of the focal plot, and manure is not counted. One amount in 'debe' and one in 'day' are not used. One plot of one acre with 3750 kg of DAP and urea (7907 kg/ha of N) was set to NA.
	Days of labour of 98 could be a code for missing (12 values); they were kept. One value of 360000 days was set to NA.
"

notes <- "
	One record for each crop on a plot in a season (long rains of 2015/2016 and short rains), for 607 households. Households without crops have one record.
	If the harvest was not finished, the farmer gave the expected harvest; this is in expected_yield and not in yield.
	hhid is the household code of the survey (as N01020101). It is the key to merge with the crop cuts in hdl:11529/10548235 (440 of its 453 farms are here; 
	the coordinates are less than 400 m apart for 95 percent) and with the soil samples in hdl:11529/10548218 (581 of its 598 households are here).
	Crop cuts and soil samples were taken on the focal plot. is_focal_plot is not a variable; the focal plot is the plot with a value for fertilizer_used.
	Only 77 households have data for the focal plot (tillage, weeding, fertilizer, intercrops, planting month); these are used for the records of that plot in the long rains. For 10 of them the plot number is not in the list of plots, and the data are not used.
	The coordinates are redacted (999) in this dataset. They are taken, with the names of the administrative units, from hdl:11529/10548230 (same households, key uniqid).
	Family and hired labour are days for all plots of the household in a season. Age, sex and education are of the head of the household.
	The animals of the household are in the long format (hhid, animal, heads).
	NOT PROCESSED: community data (prices), availability of fertilizer, groups, income of the members, other income, assets, milk and other livestock products,
	land transactions, wages, the seed amounts (focal plot), and most of the questions on the focal plot (tenure, disputes, residues, pests).
"

	uri <- "hdl:11529/10548039"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)
	ff_gps <- carobiner::get_data("hdl:11529/10548230", path, "survey")

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIMMYT",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		related_to = "survey:hdl_11529_10548235;soil:hdl_11529_10548218",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-07-07",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 60,
		carob_effort = 12
	)

	r_main <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp.dta"], FALSE)
	r_plot <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hh_plot.dta"], FALSE)
	r_mc  <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_plotmc.dta"], FALSE)
	r_mcc <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_plotmcc.dta"], FALSE)
	r_sc  <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_plotsc.dta"], FALSE)
	r_scc <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_plotscc.dta"], FALSE)
	r_mlf <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_plotmlf.dta"], FALSE)
	r_mlh <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_plotmlh.dta"], FALSE)
	r_slf <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_plotslf.dta"], FALSE)
	r_slh <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_plotslh.dta"], FALSE)
	r_roster <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_mroster.dta"], FALSE)
	r_lstock <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_lstock.dta"], FALSE)
	r_othinp <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_othinp.dta"], FALSE)
	r_seed <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_seed.dta"], FALSE)
	r_weed <- carobiner::read.dta(ff[basename(ff) == "TZAPS16_hhfp_weed.dta"], FALSE)
	r_gps <- carobiner::read.excel(ff_gps[basename(ff_gps) == "TAMASA_TZ_APS_HH_2016.xlsx"], sheet="Data")

	## plots. pos is the position of the plot in the list of the household
	plots <- data.frame(
		hh_index = r_plot$hh_index,
		plot_index = r_plot$plot_index,
		plot_id = as.character(r_plot$plot_id),
		field_size = r_plot$area_amt * ifelse(r_plot$area_unit == "acre", 0.404686, 1),
		# km
		field_distance = r_plot$distance_from_home,
		land_ownedby = r_plot$ownership,
		irrigated = r_plot$irrigation == "yes",
		erosion_control = ifelse(r_plot$erosion_control == "yes", "yes", "none")
	)
	plots <- plots[order(plots$plot_index), ]
	plots$pos <- ave(plots$plot_index, plots$hh_index, FUN=seq_along)
	plots$field_size[plots$field_size == 0] <- NA
	farm <- aggregate(plots[, "field_size", drop=FALSE], plots[, "hh_index", drop=FALSE], sum, na.rm=TRUE)
	names(farm)[2] <- "farmland"
	nplots <- table(plots$hh_index)

	## crops by plot, for the two seasons
	mc <- data.frame(hh_index=r_mc$hh_index, index=r_mc$plotmc_index, intercropped=r_mc$m_crop2 == "yes")
	mc <- mc[order(mc$index), ]
	mc$pos <- ave(mc$index, mc$hh_index, FUN=seq_along)
	n <- table(mc$hh_index)
	mc$same <- as.vector(n[as.character(mc$hh_index)] == nplots[as.character(mc$hh_index)])
	mcc <- data.frame(index=r_mcc$plotmc_index, season="long rains", group=r_mcc$m_cropg, crop=r_mcc$m_crop4, 
			share=r_mcc$m_crop5, finished=r_mcc$m_crop6 == "yes", quantity=r_mcc$m_crop7, unit=r_mcc$m_crop8)
	mcc <- merge(mcc, mc, by="index")

	sc <- data.frame(hh_index=r_sc$hh_index, index=r_sc$plotsc_index, intercropped=r_sc$s_crop2 == "yes")
	sc <- sc[order(sc$index), ]
	sc$pos <- ave(sc$index, sc$hh_index, FUN=seq_along)
	n <- table(sc$hh_index)
	sc$same <- as.vector(n[as.character(sc$hh_index)] == nplots[as.character(sc$hh_index)])
	scc <- data.frame(index=r_scc$plotsc_index, season="short rains", group=r_scc$s_cropg, crop=r_scc$s_crop4, 
			share=r_scc$s_crop5, finished=r_scc$s_crop6 == "yes", quantity=r_scc$s_crop7, unit=r_scc$s_crop8)
	scc <- merge(scc, sc, by="index")

	x <- rbind(mcc, scc)
	x <- x[x$crop != "timber", ]
	x <- x[which(x$same), ]
	x <- merge(x, plots, by=c("hh_index", "pos"))

	## harvest in kg
	unit_kg <- c(bag_100_kg=100, bag_90_kg=90, bag_50_kg=50, bag_25_kg=25, bag_10_kg=10, bag_5_kg=5,
		tonne=1000, kg=1, litre=0.75, cart=200, canter=3000, pickup=1000, crate=20)
	# estimates of the weight (kg) of local units, by crop. A debe is a tin of 20 litres; for maize it holds 18 to 19 kg
	# (Mkenda and Van Campenhout, 2011, IGC working paper on transaction costs in Tanzania). The other crops follow their bulk density.
	debe_kg <- c(maize=18.5, beans=16, cowpeas=16, pigeon_pea=16, sunflower=8, groundnut=6, sesame=11, sorghum=15, finger_millet=17, 
		wheat=16, paddy=11, soyabeans=16, field_peas=16, green_gram=16, chick_peas=16, coffee=10, avocado=13, irish_potatoes=15, 
		sweet_potatoes=14, tomatoes=12, chilies=6, fiwi=16, legume_other=16, other=12, pyrethrum=4)
	bunch_kg <- c(banana=15, veg_other=3)
	bale_kg <- c(sugar_cane=80, tobacco=80, beans=50, cassava=50, groundnut=50, veg_other=20)
	bucket10_kg <- c(irish_potatoes=8, tomatoes=8, maize=7, avocado=8, pineapple=8, sunflower=6, beans=8, okra=3)
	bucket5_kg <- c(irish_potatoes=4, tomatoes=4, beans=4, cowpeas=4, groundnut=4, field_peas=4, sunflower=3)

	kg <- unit_kg[x$unit]
	i <- x$unit == "debe"
	kg[i] <- ifelse(is.na(debe_kg[x$crop[i]]), 12, debe_kg[x$crop[i]])
	i <- x$unit == "bunch"
	kg[i] <- ifelse(is.na(bunch_kg[x$crop[i]]), 5, bunch_kg[x$crop[i]])
	i <- x$unit == "bale"
	kg[i] <- ifelse(is.na(bale_kg[x$crop[i]]), 50, bale_kg[x$crop[i]])
	i <- x$unit == "bucket_10_litre"
	kg[i] <- ifelse(is.na(bucket10_kg[x$crop[i]]), 7.5, bucket10_kg[x$crop[i]])
	i <- x$unit == "bucket_5_litre"
	kg[i] <- ifelse(is.na(bucket5_kg[x$crop[i]]), 3.75, bucket5_kg[x$crop[i]])
	# -99 is missing
	x$quantity[x$quantity < 0] <- NA
	production <- x$quantity * kg

	# part of the plot used by the crop; 'less than a quarter' is taken as one eighth
	share <- c(shfld_whole=1, shfld_3quarters=0.75, shfld_half=0.5, shfld_1quarter=0.25, shfld_ltquarter=0.125)[x$share]
	yield <- production / (x$field_size * share)
	# values that are not possible
	maxyield <- ifelse(x$group == "cereals", 15000, ifelse(x$group == "legumes_oilseeds", 5000, 60000))
	yield[which(yield > maxyield)] <- NA
	# the expected harvest was given if the harvest was not finished
	x$yield <- ifelse(x$finished, yield, NA)
	x$expected_yield <- ifelse(x$finished, NA, yield)
	x$yield_part <- ifelse(x$group == "cereals", "grain", ifelse(x$group == "roots_tubers", "tubers", 
						ifelse(x$group == "legumes_oilseeds", "seed", "fruit")))
	x$yield_isfresh <- FALSE

	crop_names <- c(amaranths="amaranth", beans="common bean", chick_peas="chickpea", chilies="chili pepper", cowpeas="cowpea",
		field_peas="pea", finger_millet="finger millet", green_gram="mung bean", irish_potatoes="potato", onions="onion", paddy="rice",
		pigeon_pea="pigeon pea", pumpkins="pumpkin", soyabeans="soybean", sugar_cane="sugarcane", sweet_potatoes="sweetpotato",
		tomatoes="tomato", yams="yam", fiwi="lablab", peaches="peach", pigeon="pigeon pea", peas="pea", legume_other="legume", 
		fruit_other="fruit", veg_other="vegetable", other="unknown")
	i <- x$crop %in% names(crop_names)
	x$crop[i] <- crop_names[x$crop[i]]
	x <- x[, c("hh_index", "plot_id", "season", "crop", "intercropped", "yield_part", "yield", "expected_yield", "yield_isfresh", 
			"field_size", "field_distance", "land_ownedby", "irrigated", "erosion_control")]

	## the focal plot (77 households), long rains
	fp <- r_main[!is.na(r_main$pp_index), ]
	till <- fp[, grep("till_1_", names(fp))]
	tnames <- gsub("till_1_", "", names(till))
	tnames[tnames == "handhoe"] <- "hoeing"
	tnames[tnames == "zerotill"] <- "none"
	tnames[tnames == "ridging"] <- "ridge tillage"
	tnames[tnames == "noother"] <- "unknown"
	till <- sapply(till, tolower) == "true"
	month <- c(nov="2015-11", dec="2015-12", jan="2016-01", feb="2016-02", mar="2016-03", apr="2016-04", may="2016-05")
	focal <- data.frame(
		hh_index = fp$hh_index,
		pp_index = fp$pp_index,
		plot_id = as.character(fp$plot_id),
		season = "long rains",
		planting_date = month[fp$mc_pmo],
		fertilizer_used = fp$fertilizer_bin == "yes",
		land_prep_method = apply(till, 1, function(i) paste(tnames[i], collapse=";")),
		weeding_times = as.integer(fp$weedings),
		soil_quality = fp$fertility,
		striga_damage = fp$striga_bin == "yes",
		land_form = fp$slpe
	)
	focal$land_prep_method[focal$land_prep_method == ""] <- NA

	# fertilizer of the focal plot (kg)
	fkg <- c(bag_100_kg=100, bag_90_kg=90, bag_50_kg=50, bag_10_kg=10, kg=1, grams=0.001)[r_othinp$amnd5]
	fert <- data.frame(pp_index=r_othinp$pp_index, type=r_othinp$inptype, kg=r_othinp$amnd4 * fkg)
	content <- data.frame(
		type = c("urea", "can_26_0_0", "sa_21_0_0", "dap", "dap_and_urea", "npk", "npk_17_17_17", "npk_20_10_10", "npk_20_20_0", "mijingu1100", "urea_and_can"),
		fertilizer_type = c("urea", "CAN", "DAS", "DAP", "DAP;urea", "NPK", "NPK", "NPK", "NPK", "Phosphate rock", "urea;CAN"),
		N = c(0.46, 0.26, 0.21, 0.18, 0.32, 0.17, 0.17, 0.20, 0.20, 0, 0.36),
		P = c(0, 0, 0, 0.201, 0.1005, 0.0742, 0.0742, 0.0436, 0.0873, 0.1396, 0),
		K = c(0, 0, 0, 0, 0, 0.1411, 0.1411, 0.0830, 0, 0, 0)
	)
	fert <- merge(fert, content, by="type")
	fert$N <- fert$N * fert$kg
	fert$P <- fert$P * fert$kg
	fert$K <- fert$K * fert$kg
	fsum <- aggregate(fert[, c("N", "P", "K")], fert[, "pp_index", drop=FALSE], sum)
	ftype <- aggregate(fert[, "fertilizer_type", drop=FALSE], fert[, "pp_index", drop=FALSE], 
			function(i) paste(sort(unique(unlist(strsplit(i, ";")))), collapse=";"))
	focal <- merge(focal, merge(fsum, ftype, by="pp_index"), by="pp_index", all.x=TRUE)
	weed <- aggregate(r_weed[, "weeding_type", drop=FALSE], r_weed[, "pp_index", drop=FALSE], function(i) paste(sort(unique(i)), collapse=";"))
	names(weed)[2] <- "weeding_method"
	focal <- merge(focal, weed, by="pp_index", all.x=TRUE)
	focal$pp_index <- NULL

	x <- merge(x, focal, by=c("hh_index", "plot_id", "season"), all.x=TRUE)
	x$N_fertilizer <- x$N / x$field_size
	x$P_fertilizer <- x$P / x$field_size
	x$K_fertilizer <- x$K / x$field_size
	i <- which(!x$fertilizer_used)
	x$N_fertilizer[i] <- x$P_fertilizer[i] <- x$K_fertilizer[i] <- 0
	x$fertilizer_type[i] <- "none"
	x$N <- x$P <- x$K <- NULL
	# 3750 kg of fertilizer on one acre
	i <- which(x$N_fertilizer > 1000)
	x$N_fertilizer[i] <- x$P_fertilizer[i] <- x$K_fertilizer[i] <- NA

	## labour: days for all plots of the household in a season
	lab <- function(r, pattern) {
		v <- as.matrix(r[, grep(pattern, names(r))])
		# one value of 360000 days
		v[v > 365] <- NA
		a <- aggregate(rowSums(v, na.rm=TRUE), r[, "hh_index", drop=FALSE], sum)
		a
	}
	lf <- rbind(data.frame(season="long rains", lab(r_mlf, "^m_flab_.*d$")), data.frame(season="short rains", lab(r_slf, "^s_flab_.*d$")))
	names(lf)[3] <- "farm_labour_hh"
	lh <- rbind(data.frame(season="long rains", lab(r_mlh, "^m_hlab_.*d$")), data.frame(season="short rains", lab(r_slh, "^s_hlab_.*d$")))
	names(lh)[3] <- "farm_labour_hired"
	x <- merge(x, lf, by=c("hh_index", "season"), all.x=TRUE)
	x <- merge(x, lh, by=c("hh_index", "season"), all.x=TRUE)

	## households
	head <- r_roster[which(r_roster$mem_relationship == "head"), ]
	head <- head[!duplicated(head$hh_index), ]
	head <- data.frame(hh_index=head$hh_index, age=head$mem_age, sex=head$mem_gender, civil_status=head$mem_marital, education=head$mem_education)

	gps <- data.frame(
		hh_index = r_gps$uniqid,
		adm1 = carobiner::fix_name(r_gps$region_name, "title"),
		adm2 = carobiner::fix_name(r_gps$district_name, "title"),
		adm3 = carobiner::fix_name(r_gps$ward, "title"),
		location = r_gps$village,
		site = r_gps$hamlet,
		latitude = r_gps$x_gps_latitude,
		longitude = r_gps$x_gps_longitude,
		elevation = r_gps$x_gps_altitude,
		geo_from_source = TRUE
	)
	gps$location[trimws(gps$location) == ""] <- NA

	h <- data.frame(
		hh_index = r_main$hh_index,
		hhid = r_main$hhid,
		trial_id = r_main$hhid,
		country = "Tanzania",
		is_survey = TRUE,
		on_farm = TRUE,
		interview_date = ifelse(r_main$enum_date == "", NA, as.character(r_main$enum_date)),
		hh_size = r_main$hhsize,
		# km
		market_distance = ifelse(r_main$mktkm < 0, NA, r_main$mktkm)
	)
	h <- merge(h, gps, by="hh_index", all.x=TRUE)
	h <- merge(h, head, by="hh_index", all.x=TRUE)
	h <- merge(h, farm, by="hh_index", all.x=TRUE)

	d <- merge(h, x, by="hh_index", all.x=TRUE)
	i <- is.na(d$planting_date)
	d$planting_date[i] <- ifelse(is.na(d$crop[i]), NA, "2016")

	long <- data.frame(
		hhid = h$hhid[match(r_lstock$hh_index, h$hh_index)],
		animal = c(local_cow="cattle", local_bull="cattle", local_calves="cattle", improved_cow="cattle", improved_bull="cattle", 
			improved_calves="cattle", sheep="sheep", goat_local="goat", goat_dairy="goat", chicken_indigenous="chicken", 
			chicken_improved="chicken", pigs="pig", rabbits="rabbit", ducks_geese="duck;goose")[r_lstock$lstock_type],
		heads = r_lstock$grade_cow_lstock_apr16
	)
	long <- long[!is.na(long$hhid) & !is.na(long$animal), ]
	d$hh_index <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
