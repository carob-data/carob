# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# erosion_control: structures to control erosion on the plot (as in the 2016 wave, hdl:11529/10548039)

## NEW VALUES
# disease: "maize lethal necrosis"

carob_script <- function(path) {

"
TAMASA Tanzania.  Agronomy Panel Survey (APS) 2017. Household data

The 2017 Agronomy Panel Survey (APS) for Tanzania is the second wave of a yearly farm household panel dataset collected under the BMGF-funded project Taking Maize Agronomy to Scale in Africa (TAMASA), in collaboration with the Sustainable Intensification Innovation Lab (SIIL). The APS is a detailed farm household survey with agronomic, yield and soils components for a focal field. This is a yearly panel survey, i.e. data are collected on the same households and fields every year for the duration of the project.
"

issues <- "
	Most harvests (80 percent) were not finished at the time of the interview; the farmer's estimate is in expected_yield.
	Bunches, buckets, crates, carts, litres and debes of crops other than maize have no weight with a source; yield is NA.
	A debe of maize is 18.5 kg (18 to 19 kg in Mkenda and Van Campenhout, 2011, IGC working paper).
	Use of 'less than a quarter' of a plot is taken as one eighth of the plot, as in the 2016 wave.
	The composition of Minjingu Mazao is not known; N, P and K are NA for these plots.
"

notes <- "
	One record for each crop on a plot in a season (long rains 2016/2017 and short rains 2016/2017).
	hhid is the key to merge with the crop cuts (hdl:11529/10548242) and with the 2016 wave (hdl:11529/10548039).
	The coordinates are masked (999); they are from the crop cuts of the same households (hdl:11529/10548242).
	Two households are not in the crop cuts; their coordinates are the mean of the other households of their site.
	The planting month is from the focal plot; for other plots only the year is given.
	Fertilizer, seed, tillage and other management data are only available for the focal plot in the long rains.
	Fertilizer and seed amounts were divided by the area of the plot. N above 1000 and seed above 250 kg/ha were set to NA.
	Harvests of zero were set to NA.
	Yields below 10 kg/ha, and above 15 t/ha (cereals), 5 t/ha (legumes, oilseeds) and 60 t/ha (other crops), were set to NA.
	Labour is in days for all activities on a plot in a season (men, women and children).
	12 crop records of three households without household data, and records without a named crop, were removed.
	Labour of more than 365 days for one activity was set to NA.
	The animals of the household are in the long format (hhid, animal, heads).
	NOT PROCESSED: community data, prices and sales of the 2015/16 harvest, access to fertilizer, groups, income, milk.
	NOT PROCESSED: plant and row spacing (in the quadrats of the crop cuts), pigeon pea quadrats, wages.
	MISSING: moisture of the harvest, exact dates, fertilizer on other plots than the focal plot.
"

	uri <- "hdl:11529/10548038"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)
	ff_gps <- carobiner::get_data("hdl:11529/10548242", path, "survey")

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIMMYT;MSU;WUR;TARI",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;expected_yield",
		related_to = "survey:hdl_11529_10548242;survey:hdl_11529_10548039;survey:hdl_11529_10548237;survey:hdl_11529_10548236;soil:hdl_11529_10548153",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	r_hh <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_hh.dta"])
	r_roster <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_hh_mroster.dta"])
	r_plot <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_hh_plot.dta"])
	r_mc <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_hh_plotmc.dta"])
	r_mcc <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_hh_plotmcc.dta"])
	r_sc <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_hh_plotsc.dta"])
	r_scc <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_hh_plotscc.dta"])
	r_ml <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_hh_plotml.dta"])
	r_sl <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_hh_plotsl.dta"])
	r_fp <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_fp.dta"])
	r_inp <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_fp_othinp.dta"])
	r_seed <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_fp_seed.dta"])
	r_weed <- carobiner::read.dta(ff[basename(ff) == "TZAPS17_fp_weed.dta"])
	r_gps <- carobiner::read.excel(ff_gps[basename(ff_gps) == "TAMASA_TZ_APS_2017_CC_MaizeYield.xlsx"], sheet="Raw data", n_max=1738)

	## units of weight in kg. Units without a known weight are not included
	units <- data.frame(
		unit = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 16),
		kg = c(120, 100, 70, 50, 25, 10, 5, 2, 1, 1000, 0.001)
	)

	## plots
	plots <- data.frame(
		hh_index = r_plot$hh_index,
		plot_id = as.character(r_plot$plot_id),
		# acre, ha, m2
		field_size = r_plot$plot_area_a * c(0.40468564, 1, 0.0001)[r_plot$plot_area_u],
		# km
		field_distance = r_plot$p1,
		land_ownedby = c("owned_informal", "owned_formal", "certificate", "rented_cash", "rented_share", "borrowed", "shared")[r_plot$p6],
		irrigated = r_plot$p13 == 1,
		erosion_control = ifelse(r_plot$p15 == 1, "yes", "none")
	)
	plots$land_ownedby[r_plot$p6 == 99] <- "other"
	farm <- aggregate(plots[, "field_size", drop=FALSE], plots[, "hh_index", drop=FALSE], sum)
	names(farm)[2] <- "farmland"

	## crops by plot, for the two seasons
	mc <- data.frame(index=r_mc$pmc_index, hh_index=r_mc$hh_index, plot_id=as.character(r_mc$mc1), intercropped=r_mc$mc5 == 1)
	mcc <- data.frame(index=r_mcc$pmc_index, season="long rains", group=r_mcc$mc7, crop=r_mcc$mc8,
		share=r_mcc$mc9, finished=r_mcc$mc10 == 1, quantity=r_mcc$mc11, unit=r_mcc$mc12)
	sc <- data.frame(index=r_sc$psc_index, hh_index=r_sc$hh_index, plot_id=as.character(r_sc$sc1), intercropped=r_sc$sc5 == 1)
	scc <- data.frame(index=r_scc$psc_index, season="short rains", group=r_scc$sc7, crop=r_scc$sc8,
		share=r_scc$sc9, finished=r_scc$sc10 == 1, quantity=r_scc$sc11, unit=r_scc$sc12)
	x <- rbind(merge(mcc, mc, by="index"), merge(scc, sc, by="index"))
	x$index <- NULL
	x <- merge(x, plots, by=c("hh_index", "plot_id"), all.x=TRUE)
	x <- merge(x, units, by="unit", all.x=TRUE)
	i <- x$unit == 10 & x$crop == "maize"
	x$kg[i] <- 18.5

	## crop names
	crop_names <- data.frame(
		crop = c("amaranths", "bambara_nuts", "beans", "bulrush_millet", "chick_peas", "chilies", "cocoyams", "cowpeas", "egg_plant",
			"field_peas", "finger_millet", "fiwi", "green_gram", "irish_potatoes", "onions", "paddy", "passion_fruit", "peaches", "pears",
			"pearl_millet", "pigeon_pea", "pumpkins", "soyabeans", "sugar_cane", "sweet_potatoes", "tomatoes", "yams",
			"cereal_other", "legume_other", "fruit_other", "veg_other", "root_other"),
		name = c("amaranth", "bambara groundnut", "common bean", "pearl millet", "chickpea", "chili pepper", "taro", "cowpea", "eggplant",
			"pea", "finger millet", "lablab", "mung bean", "potato", "onion", "rice", "passion fruit", "peach", "pear",
			"pearl millet", "pigeon pea", "pumpkin", "soybean", "sugarcane", "sweetpotato", "tomato", "yam",
			"cereal", "legume", "fruit", "vegetable", "root crop")
	)
	x <- merge(x, crop_names, by="crop", all.x=TRUE)
	x$crop <- ifelse(is.na(x$name), x$crop, x$name)
	x$name <- NULL
	# trees, fallow and crops without a name
	x <- x[!(x$crop %in% c("other", "timber", "fence_tree", "cash_other", "")), ]

	## yield; -99 is missing
	x$quantity[x$quantity <= 0] <- NA
	share <- c(1, 0.75, 0.5, 0.25, 0.125)[x$share]
	yield <- x$quantity * x$kg / (x$field_size * share)
	maxyield <- ifelse(x$group == "cereals", 15000, ifelse(x$group == "legumes_oilseeds", 5000, 60000))
	yield[which(yield < 10 | yield > maxyield)] <- NA
	x$yield <- ifelse(x$finished, yield, NA)
	x$expected_yield <- ifelse(x$finished, NA, yield)
	x$yield_isfresh <- TRUE
	x$yield_part <- ifelse(x$group == "cereals", "grain", ifelse(x$group == "legumes_oilseeds", "seed", ifelse(x$group == "roots_tubers", "tubers", "fruit")))
	x$yield_part[x$crop %in% c("cassava", "sweetpotato", "carrot")] <- "roots"
	x$yield_part[x$crop == "onion"] <- "bulbs"
	x$yield_part[x$crop == "ginger"] <- "rhizome"
	x$yield_part[x$crop %in% c("amaranth", "spinach", "cabbage", "tobacco", "sisal", "tea", "gesho", "vegetable")] <- "leaves"
	x$yield_part[x$crop %in% c("sugarcane", "bamboo")] <- "stems"
	x$yield_part[x$crop == "pyrethrum"] <- "flowers"
	x$yield_part[x$crop %in% c("coffee", "cotton")] <- "seed"

	## labour: days on a plot in a season. -99 is missing
	fam <- c("flab_lm", "flab_lw", "flab_lc", "flab_pm", "flab_pw", "flab_pc", "flab_wm", "flab_ww", "flab_wc", "flab_rm", "flab_rw", "flab_rc", "flab_hm", "flab_hw", "flab_hc")
	hired <- c("hlab_lm", "hlab_lf", "hlab_lc", "hlab_pm", "hlab_pf", "hlab_pc", "hlab_wm", "hlab_wf", "hlab_wc", "hlab_rm", "hlab_rf", "hlab_rc", "hlab_hm", "hlab_hf", "hlab_hc")
	lab <- rbind(
		data.frame(hh_index=r_ml$hh_index, plot_id=as.character(r_ml$pl1), season="long rains", fbin=r_ml$flab_bin, hbin=r_ml$hlab_bin, r_ml[, c(fam, hired)]),
		data.frame(hh_index=r_sl$hh_index, plot_id=as.character(r_sl$spl1), season="short rains", fbin=r_sl$sflab_bin, hbin=r_sl$shlab_bin, stats::setNames(r_sl[, paste0("s", c(fam, hired))], c(fam, hired)))
	)
	bad <- rowSums(lab[, c(fam, hired)] < 0 | lab[, c(fam, hired)] > 365, na.rm=TRUE) > 0
	lab$plot_labour_hh <- ifelse(is.na(lab$fbin) | bad, NA, rowSums(lab[, fam], na.rm=TRUE))
	lab$plot_labour_hired <- ifelse(is.na(lab$hbin) | bad, NA, rowSums(lab[, hired], na.rm=TRUE))
	lab <- lab[!is.na(lab$plot_id), c("hh_index", "plot_id", "season", "plot_labour_hh", "plot_labour_hired")]
	x <- merge(x, lab, by=c("hh_index", "plot_id", "season"), all.x=TRUE)

	## the focal plot
	fp <- data.frame(
		fp_index = r_fp$fp_index,
		hhid = r_fp$hhid,
		plot_id = as.character(r_fp$plotid),
		season = "long rains",
		area = r_fp$area_est * 0.40468564,
		fertilizer_used = r_fp$fertilizer_bin == 1,
		OM_used = r_fp$fmanr3 %in% 1 | r_fp$cmanr3 %in% 1,
		irrigation_method = c("unknown", "furrow", "unknown", "manual")[r_fp$irrig_typ],
		land_prep_method = trimws(r_fp$till_),
		weeding_times = as.integer(r_fp$weedings),
		soil_quality = c("not fertile", "moderate", "fertile", "very fertile")[r_fp$fertility],
		land_form = c("flat", "moderate slope", "moderate terraced", "steep slope", "steep terraced")[r_fp$slpe],
		landscape_position = c("upper slope", "middle slope", "lower slope")[r_fp$position],
		striga_infected = ifelse(r_fp$striga_bin == 98, NA, r_fp$striga_bin == 1),
		disease = ifelse(r_fp$dis_typ == 1, "maize lethal necrosis", NA),
		previous_crop = r_fp$h_y1_m2
	)
	till <- c("hoeing", "basins", "none", "ploughing", "ripping", "ridge tillage", "bunding", "mounding", NA)
	fp$land_prep_method <- sapply(strsplit(fp$land_prep_method, " "), function(i) paste(na.omit(till[as.integer(i)]), collapse=";"))
	fp$land_prep_method[fp$land_prep_method == ""] <- NA
	previous <- c("maize", "rice", "sorghum", "pearl millet", "finger millet", "wheat", "barley", "pigeon pea", "common bean", "cowpea", "mung bean",
		"chickpea", "bambara groundnut", "pea", "sunflower", "sesame", "groundnut", "soybean", "castor bean", "cassava", "sweetpotato", "potato",
		"yam", "taro", "onion", "ginger", "cabbage", "tomato", "spinach", "carrot", "chili pepper", "amaranth", "pumpkin", "cucumber", "eggplant",
		"watermelon", "cauliflower", "okra", "lablab", "cotton", "tobacco")
	fp$previous_crop <- sapply(strsplit(fp$previous_crop, " "), function(i) paste(na.omit(previous[as.integer(i)]), collapse=";"))
	fp$previous_crop[fp$previous_crop == ""] <- NA

	# inputs. Nutrients in percent, from the names on the form. The only NPK (code 1) is 23:23:23
	content <- data.frame(
		code = c(1, 15, 16, 17, 25, 51, 52, 53, 54),
		fertilizer_type = c("NPK", "DAP", "CAN", "urea", "DAS", "Minjingu", "NPK", "urea;DAS", "NPK"),
		N = c(23, 18, 26, 46, 21, NA, 23, 40, 15),
		P = c(23 * 0.4364, 20.1, 0, 0, 0, NA, 10 * 0.4364, 0, 9 * 0.4364),
		K = c(23 * 0.8301, 0, 0, 0, 0, NA, 5 * 0.8301, 0, 20 * 0.8301)
	)
	inputs <- rbind(
		data.frame(fp_index=r_fp$fp_index, code=r_fp$amnd0, quantity=r_fp$amnd4, unit=r_fp$amnd5),
		data.frame(fp_index=r_inp$fp_index, code=r_inp$ramnd0, quantity=r_inp$ramnd4, unit=r_inp$ramnd5)
	)
	fp$insecticide_used <- fp$fp_index %in% inputs$fp_index[inputs$code %in% 35]
	fp$herbicide_used <- fp$fp_index %in% c(inputs$fp_index[inputs$code %in% 36], r_weed$fp_index[r_weed$weeding_typ == 2])
	fp$fungicide_used <- fp$fp_index %in% inputs$fp_index[inputs$code %in% 37]
	om <- data.frame(code=38:43, OM_type=c("poultry manure", "cattle dung", "animal dung", "poultry manure", "compost", "compost"))
	om <- merge(inputs, om, by="code")
	om <- aggregate(om[, "OM_type", drop=FALSE], om[, "fp_index", drop=FALSE], function(i) paste(sort(unique(i)), collapse=";"))
	fp <- merge(fp, om, by="fp_index", all.x=TRUE)
	fp$OM_used <- fp$OM_used | !is.na(fp$OM_type)
	fp$OM_type[!fp$OM_used] <- "none"

	fert <- merge(inputs, content, by="code")
	fert <- merge(fert, units, by="unit", all.x=TRUE)
	fert$kg <- fert$quantity * fert$kg
	fert[, c("N", "P", "K")] <- fert[, c("N", "P", "K")] * fert$kg / 100
	fsum <- aggregate(fert[, c("N", "P", "K")], fert[, "fp_index", drop=FALSE], sum)
	ftype <- aggregate(fert[, "fertilizer_type", drop=FALSE], fert[, "fp_index", drop=FALSE],
			function(i) paste(sort(unique(unlist(strsplit(i, ";")))), collapse=";"))
	fp <- merge(fp, merge(fsum, ftype, by="fp_index"), by="fp_index", all.x=TRUE)
	fp$fertilizer_used[!is.na(fp$fertilizer_type)] <- TRUE
	fp$N_fertilizer <- fp$N / fp$area
	fp$P_fertilizer <- fp$P / fp$area
	fp$K_fertilizer <- fp$K / fp$area
	i <- which(fp$N_fertilizer > 1000)
	fp$N_fertilizer[i] <- fp$P_fertilizer[i] <- fp$K_fertilizer[i] <- NA
	i <- !fp$fertilizer_used
	fp$N_fertilizer[i] <- fp$P_fertilizer[i] <- fp$K_fertilizer[i] <- 0
	fp$fertilizer_type[i] <- "none"

	r_weed$weeding_method <- c("manual", "herbicide")[r_weed$weeding_typ]
	weed <- aggregate(r_weed[, "weeding_method", drop=FALSE], r_weed[, "fp_index", drop=FALSE], function(i) paste(sort(unique(i)), collapse=";"))
	fp <- merge(fp, weed, by="fp_index", all.x=TRUE)

	# seed, by crop
	seed <- rbind(
		data.frame(fp_index=r_fp$fp_index, season=r_fp$seedseas, code=r_fp$seed1, type=r_fp$seed2, quantity=r_fp$seed3, unit=r_fp$seed4, source=r_fp$seed6),
		data.frame(fp_index=r_seed$fp_index, season=r_seed$rseedseas, code=r_seed$rseed1, type=r_seed$rseed2, quantity=r_seed$rseed3, unit=r_seed$rseed4, source=r_seed$rseed6)
	)
	seed <- seed[seed$season == 1 & seed$code < 99, ]
	seed$crop <- c("maize", "maize", "maize", "common bean", "cowpea", "bambara groundnut", "pea", "groundnut", "pigeon pea", "lablab")[seed$code]
	seed <- merge(seed, units, by="unit", all.x=TRUE)
	seed$kg[seed$unit == 10 & seed$crop == "maize"] <- 18.5
	seed$seed_rate <- seed$quantity * seed$kg
	seed$variety_type <- c("improved", "improved, recycled", "local", "local, recycled")[seed$type]
	seed$seed_source <- c("small trader", "stockist", "large company", "NGO", "cooperative", "farmer group", "own production", "own production", "other farmer", "extension agent")[seed$source]
	key <- seed[, c("fp_index", "crop")]
	seed <- merge(
		aggregate(seed[, "seed_rate", drop=FALSE], key, function(i) sum(i)),
		aggregate(seed[, c("variety_type", "seed_source")], key, function(i) paste(sort(unique(i)), collapse=";")),
		by=c("fp_index", "crop"))
	seed$variety_type[seed$variety_type == ""] <- NA
	seed$seed_source[seed$seed_source == ""] <- NA

	# months of planting and harvest of the crops on the focal plot
	months <- rbind(
		data.frame(fp_index=r_fp$fp_index, season="long rains", crop=r_fp$mc_crop, plant=r_fp$mc_pmo, harvest=r_fp$mc_hmo),
		data.frame(fp_index=r_fp$fp_index, season="long rains", crop=r_fp$i1_crop, plant=r_fp$i1_pmo, harvest=r_fp$i1_hmo),
		data.frame(fp_index=r_fp$fp_index, season="long rains", crop=r_fp$i2_crop, plant=r_fp$i2_pmo, harvest=r_fp$i2_hmo),
		data.frame(fp_index=r_fp$fp_index, season="long rains", crop=r_fp$i3_crop, plant=r_fp$i3_pmo, harvest=r_fp$i3_hmo),
		data.frame(fp_index=r_fp$fp_index, season="long rains", crop=r_fp$i4_crop, plant=r_fp$i4_pmo, harvest=r_fp$i4_hmo),
		data.frame(fp_index=r_fp$fp_index, season="short rains", crop=r_fp$smc_crop, plant=r_fp$smc_pmo, harvest=r_fp$smc_hmo),
		data.frame(fp_index=r_fp$fp_index, season="short rains", crop=r_fp$si1_crop, plant=r_fp$si1_pmo, harvest=r_fp$si1_hmo),
		data.frame(fp_index=r_fp$fp_index, season="short rains", crop=r_fp$si2_crop, plant=r_fp$si2_pmo, harvest=r_fp$si2_hmo)
	)
	months <- months[months$crop != "" & !is.na(months$plant), ]
	months <- merge(months, crop_names, by="crop", all.x=TRUE)
	months$crop <- ifelse(is.na(months$name), months$crop, months$name)
	months <- months[!duplicated(months[, c("fp_index", "season", "crop")]), ]
	# planted from August 2016. The harvest is in 2017, or in the last months of 2016
	months$planting_date <- paste0(ifelse(months$plant >= 8, 2016, 2017), "-", formatC(months$plant, width=2, flag="0"))
	months$harvest_date <- paste0(ifelse(months$season == "short rains" & months$harvest >= 9, 2016, 2017), "-", formatC(months$harvest, width=2, flag="0"))
	i <- months$harvest_date <= months$planting_date
	months$harvest_date[i] <- NA
	months <- merge(months, fp[, c("fp_index", "hhid", "plot_id")], by="fp_index")
	months <- months[, c("hhid", "plot_id", "season", "crop", "planting_date", "harvest_date")]

	seed <- merge(seed, fp[, c("fp_index", "hhid", "plot_id", "season", "area")], by="fp_index")
	seed$seed_rate <- seed$seed_rate / seed$area
	seed$seed_rate[which(seed$seed_rate > 250)] <- NA
	seed <- seed[, c("hhid", "plot_id", "season", "crop", "seed_rate", "variety_type", "seed_source")]
	fp <- fp[, !(names(fp) %in% c("fp_index", "area", "N", "P", "K"))]

	## coordinates and names of the administrative units
	names(r_gps)[c(3, 13:15)] <- c("district", "latitude", "longitude", "elevation")
	gps <- data.frame(
		hhid = r_gps$HHID,
		acres = as.numeric(r_gps[, 16]),
		latitude = as.numeric(r_gps$latitude),
		longitude = as.numeric(r_gps$longitude),
		elevation = as.numeric(r_gps$elevation)
	)
	# this code was used for two farms in the crop cuts; this household has the field of one acre
	gps <- gps[which(!is.na(gps$latitude) & !(gps$hhid == "S08010301" & gps$acres != 1)), ]
	gps <- aggregate(gps[, c("latitude", "longitude", "elevation")], gps[, "hhid", drop=FALSE], mean, na.rm=TRUE)

	adm <- data.frame(
		dcode = c("N0101", "N0102", "N0103", "N0301", "N0302", "N0303", "N0304", "N0305", "N0401", "N0402", "N0403", "N0404", "S0201",
			"S0202", "S0203", "S0501", "S0601", "S0602", "S0603", "S0701", "S0702", "S0801", "S0802", "S0901", "S0902"),
		adm1 = c("Arusha", "Arusha", "Arusha", "Kilimanjaro", "Kilimanjaro", "Kilimanjaro", "Kilimanjaro", "Kilimanjaro", "Manyara", "Manyara",
			"Manyara", "Manyara", "Iringa", "Iringa", "Iringa", "Mbeya", "Njombe", "Njombe", "Njombe", "Rukwa", "Rukwa", "Ruvuma", "Ruvuma", "Songwe", "Songwe"),
		adm2 = c("Arumeru", "Karatu", "Monduli", "Hai", "Moshi Rural", "Mwanga", "Rombo", "Siha", "Babati", "Hanang", "Kiteto", "Mbulu", "Iringa Rural",
			"Kilolo", "Mufindi", "Mbeya Rural", "Ludewa", "Njombe Urban", "Wanging'ombe", "Nkasi", "Sumbawanga Rural", "Namtumbo", "Songea Rural", "Mbozi", "Momba")
	)

	## households
	head <- r_roster[which(r_roster$dem3 == 1), ]
	head <- data.frame(
		hh_index = head$hh_index,
		age = ifelse(head$dem1 < 12 | head$dem1 > 110, NA, head$dem1),
		sex = c("male", "female")[head$dem2],
		civil_status = c("single", "married", "married", "divorced", "widowed", "separated")[head$dem4],
		education = as.character(cut(head$dem6, c(-1, 0, 1, 9, 15, 19, 24, 25), labels=c("none", "pre-school", "primary", "secondary", "college", "university", "postgraduate")))
	)
	head <- head[!duplicated(head$hh_index), ]

	h <- data.frame(
		hh_index = r_hh$hh_index,
		hhid = r_hh$hhid,
		trial_id = r_hh$hhid,
		country = "Tanzania",
		dcode = r_hh$dcode,
		adm3 = ifelse(r_hh$ward == "OTHER", r_hh$ward_alt, r_hh$ward),
		location = ifelse(r_hh$village == "OTHER", r_hh$village_alt, r_hh$village),
		site = ifelse(r_hh$hamlet == "OTHER", r_hh$hamlet_alt, r_hh$hamlet),
		is_survey = TRUE,
		on_farm = TRUE,
		interview_date = as.character(as.Date(r_hh$enum_date)),
		hh_size = r_hh$hhsize,
		# km
		market_distance = ifelse(r_hh$dmkt < 0, NA, r_hh$dmkt)
	)
	h$adm3 <- carobiner::fix_name(gsub("_", " ", h$adm3), "title")
	h$location <- carobiner::fix_name(gsub("_", " ", h$location), "title")
	h$site <- carobiner::fix_name(gsub("_", " ", h$site), "title")
	h$site[h$site == ""] <- NA
	h <- merge(h, adm, by="dcode", all.x=TRUE)
	h <- merge(h, gps, by="hhid", all.x=TRUE)
	h$geo_from_source <- !is.na(h$latitude)
	h$geo_source <- ifelse(is.na(h$latitude), "mean of the other households of the site", NA)
	for (v in c("latitude", "longitude", "elevation")) {
		m <- ave(h[[v]], substr(h$hhid, 1, 7), FUN=function(i) mean(i, na.rm=TRUE))
		h[[v]] <- ifelse(is.na(h[[v]]), m, h[[v]])
	}
	h$dcode <- NULL
	h <- merge(h, head, by="hh_index", all.x=TRUE)
	h <- merge(h, farm, by="hh_index", all.x=TRUE)

	d <- merge(h, x[, c("hh_index", "plot_id", "season", "crop", "intercropped", "yield_part", "yield", "expected_yield", "yield_isfresh",
		"field_size", "field_distance", "land_ownedby", "irrigated", "erosion_control", "plot_labour_hh", "plot_labour_hired")], by="hh_index")
	d <- merge(d, fp, by=c("hhid", "plot_id", "season"), all.x=TRUE)
	d <- merge(d, seed, by=c("hhid", "plot_id", "season", "crop"), all.x=TRUE)
	d <- merge(d, months, by=c("hhid", "plot_id", "season", "crop"), all.x=TRUE)
	i <- is.na(d$planting_date)
	d$planting_date[i] <- ifelse(d$season[i] == "long rains", "2017", "2016")
	d$hh_index <- NULL

	## livestock
	animals <- c(ls2a="cattle", ls2b="cattle", ls2c="cattle", ls2d="cattle", ls2e="cattle", ls2f="cattle", ls2g="sheep", ls2h="goat", ls2i="goat",
		ls2j="pig", ls2k="chicken", ls2l="chicken", ls2m="duck;goose", ls2n="turkey", ls2o="rabbit", ls2r="guinea pig")
	long <- stats::reshape(r_hh[, c("hhid", names(animals))], direction="long", varying=names(animals), v.names="heads", times=animals, timevar="animal", idvar="hhid2", ids=1:nrow(r_hh))
	long <- long[!is.na(long$heads) & long$heads > 0, ]
	long <- long[long$hhid %in% d$hhid, ]
	long <- aggregate(long[, "heads", drop=FALSE], long[, c("hhid", "animal")], sum)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
