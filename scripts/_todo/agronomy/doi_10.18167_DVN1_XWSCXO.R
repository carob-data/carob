# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_id: identifier of the banana plant (mat)
# ratoon_number: crop cycle (0 = planted crop, 1 = first ratoon, ...)
# hands_per_bunch, fingers_per_bunch: number of hands and of fingers (fruits) of the bunch at flowering
# green_leaf_number: number of functional leaves at flowering
# inflorescence_date: inflorescence first visible
# bunch_emergence_date: bunch fully emerged
# stem_girth_10, stem_girth_100: girth of the pseudostem at 10 and 100 cm above the soil, cm
# cover_crop_part: sampled part of the cover crop ("green", "senescent", "roots")
# cover_crop_dmy: dry matter of that part of the cover crop, kg/ha
# cover_crop_N, cover_crop_C: nitrogen and carbon concentration of that part, mg/g
# weed_N, weed_C: nitrogen and carbon concentration of the weeds, mg/g
# soil_position: where the soil was sampled ("banana row", "inter-row")

## NEW VALUES
# cover_crop: Arachis repens (perennial legume; terminag has pinto peanut for A. pintoi)


carob_script <- function(path) {

"
Growth and nitrogen dynamics dataset from a three-Cycle Banana (CIRAD 925) experiment comparing cover crops and fertilization strategies on andosol in Guadeloupe (2021–2022)

This dataset was generated from a field experiment conducted at the Neufchâteau research station in Guadeloupe between 2021 and 2022 under banana cultivation on an Andosol. The experiment evaluated the effects of different cover crop species and fertilization strategies on banana growth, cover crop development and soil mineral nitrogen dynamics. The banana hybrid 'CIRAD 925' was grown under five management treatments combining two cover crops (Arachis repens, a legume, and Brachiaria mutica, a grass), two fertilization strategies (organic fertilization suitable for organic farming and mineral fertilization), and a control treatment without cover crop receiving mineral fertilization. The experiment followed a randomized complete block design with four replicates.

The dataset includes three crop cycles and contains measurements of banana growth (plant circumference, leaf nitrogen concentration, flowering parameters, plant height, number of leaves and bunch weight), cover crop biomass production and nitrogen concentration, including separate measurements of green and senescent biomass for Brachiaria mutica. Soil mineral nitrogen dynamics (NO3 and NH4) were monitored monthly at two soil depths (0–30 and 30–60 cm) and at two sampling positions (banana row and inter-row), using composite soil samples for each plot.

A tropical cyclone occurring in September 2022 affected the experiment, resulting in missing end-of-cycle banana growth measurements for some plots.
"

issues <- "
	Irrigation is not reported.
	Five plants were harvested without a bunch weight (1 in the first cycle and 4 in the second).
"

notes <- "
	Each record is a banana plant in a crop cycle; there are 10 plants per plot.
	yield is the weight of the bunch, the only part that was weighed on all plants, times 1250 plants/ha.
	Many plants of the second cycle and all of the third were not harvested because of a cyclone in September 2022.
	Fertilizer and organic fertilizer rates are per year (12 applications), not per crop cycle.
	Fertilizer and weeding dates run to the last harvest or observation of the cycle; some weedings were before planting.
	Long table: growth is per plant (plant_id, ratoon_number); cover crop, weeds and soil are per plot.
	Plant population \"1250 plant/m2\" is per ha (100 g of 14% N, 12 times a year, is 210 kg N/ha).
	The organic fertilizer is AB'Flor 7-5-7 (N-P2O5-K2O); the mineral fertilizer is NPK 14-4-26.
	Manual weeding of 2021-01-01 is listed between October and November 2021; read as 2021-11-01.
	Plant OL2-8: inflorescence date 2021-01-06 is before planting; read as 2022-01-06 (bunch emerged 2022-01-11).
	Plot ML2, 2022-08-02: negative weed biomass removed.
	LAI is estimated from the stem girth by the authors. A stem girth of 0 is removed.

	NOT PROCESSED: management: mowing, sucker removal and tarp installation dates.
	NOT PROCESSED: C10: BAN_DM_g (estimated from stem girth).
	NOT PROCESSED: HARVEST: fruits, stalks and male flower (estimated from the bunch weight); DM_ratio.
"

	uri <- "doi:10.18167/DVN1/XWSCXO"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1016/j.eja.2025.127670",
		project = NA,
		design = "randomized complete block; 4 blocks",
		data_type = "experiment",
		treatment_vars = "cover_crop;OM_used;fertilizer_used;N_fertilizer;N_organic",
		response_vars = "yield;leaf_N;cover_crop_dmy;soil_NO3;soil_NH4;soil_N_min_total",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "1.Climate.xlsx"]
	f2 <- ff[basename(ff) == "2.management.xlsx"]
	f3 <- ff[basename(ff) == "3.banana_cycle_1.xlsx"]
	f4 <- ff[basename(ff) == "4.banana_cycle_2.xlsx"]
	f5 <- ff[basename(ff) == "5.banana_cycle_3.xlsx"]
	f6 <- ff[basename(ff) == "6.cover_crop.xlsx"]
	f7 <- ff[basename(ff) == "7.Soil_N.xlsx"]

	na <- c("", " ", "NA")
	r1 <- carobiner::read.excel(f1, sheet="NCT_2021_2022", na=na)
	r2 <- carobiner::read.excel(f2, sheet="farming_practices", na=na, skip=2, col_names=c("date", "OL", "OG", "ML", "MG", "BS"))
	r3f <- carobiner::read.excel(f3, sheet="FLOWERING", na=na, guess_max=2000)
	r3h <- carobiner::read.excel(f3, sheet="HARVEST", na=na, guess_max=2000)
	r3g <- carobiner::read.excel(f3, sheet="C10", na=na, guess_max=3000)
	r4f <- carobiner::read.excel(f4, sheet="FLOWERING", na=na, guess_max=2000)
	r4h <- carobiner::read.excel(f4, sheet="HARVEST", na=na, guess_max=2000)
	r4g <- carobiner::read.excel(f4, sheet="C10", na=na, guess_max=3000)
	r5f <- carobiner::read.excel(f5, sheet="FLOWERING", na=na, guess_max=2000)
	r5g <- carobiner::read.excel(f5, sheet="C10", na=na, guess_max=3000)
	r6 <- carobiner::read.excel(f6, sheet="cover_crop", na=na)
	r7 <- carobiner::read.excel(f7, sheet="Soil_N", na=na, guess_max=2000)

	## d1: plants, flowering
	r3f$ratoon_number <- 0L
	r4f$ratoon_number <- 1L
	r5f$ratoon_number <- 2L
	r4f$ht <- as.numeric(r4f$ht)   # no data
	rf <- carobiner::bindr(r3f, r4f, r5f)
	d1 <- data.frame(
		treatment = rf$Treatment,
		rep = as.integer(rf$Block),
		plot_id = gsub(" ", "", rf$Plot),
		plant_id = rf$Banana_ID,
		ratoon_number = rf$ratoon_number,
		planting_date = as.character(as.Date(rf$Planting_date)),
		inflorescence_date = as.character(as.Date(rf$Inflorescence_Emergence_date)),
		bunch_emergence_date = as.character(as.Date(rf$Bunch_Emergence_date)),
		flowering_date = as.character(as.Date(rf$Flowering_date)),
		plant_height = rf$ht,
		hands_per_bunch = rf$NDM,
		fingers_per_bunch = rf$NDD,
		green_leaf_number = rf$NF
	)
	d1$inflorescence_date[d1$plant_id == "OL2-8" & d1$ratoon_number == 0] <- "2022-01-06"   # 2021-01-06

	## d2: harvest, g per plant
	r3h$ratoon_number <- 0L
	r4h$ratoon_number <- 1L
	rh <- carobiner::bindr(r3h, r4h)
	d2 <- data.frame(
		plant_id = rh$Banana_ID,
		ratoon_number = rh$ratoon_number,
		harvest_date = as.character(as.Date(rh$Harvest_date)),
		yield = rh$Bunch_FM_g * 1250 / 1000,
		yield_moisture = 100 * (1 - rh$Bunch_DM_g / rh$Bunch_FM_g)
	)
	d <- merge(d1, d2, by=c("plant_id", "ratoon_number"), all.x=TRUE)

	## d3: dates of the operations in each treatment and crop cycle
	d3 <- data.frame(date = as.character(as.Date(r2$date)), stack(r2[, c("OL", "OG", "ML", "MG", "BS")]))
	names(d3) <- c("date", "operation", "treatment")
	d3 <- d3[!is.na(d3$operation), ]
	d3$date[d3$date == "2021-01-01"] <- "2021-11-01"
	d3 <- d3[order(d3$date), ]
	d3 <- merge(d3, data.frame(ratoon_number=0:2, end=c("2022-05-23", "2022-09-15", "2022-09-15")))
	d3 <- d3[d3$date <= d3$end, ]
	key <- c("treatment", "ratoon_number")
	fert <- aggregate(cbind(applied=date) ~ treatment + ratoon_number, FUN=paste, collapse=";",
		data=d3[grepl("fertilization", d3$operation, ignore.case=TRUE), ])
	weed <- d3[grepl("manual weeding", d3$operation, ignore.case=TRUE), ]
	weed <- merge(
		aggregate(cbind(weeding_dates=date) ~ treatment + ratoon_number, data=weed, FUN=paste, collapse=";"),
		aggregate(cbind(weeding_times=date) ~ treatment + ratoon_number, data=weed, FUN=length), by=key)
	d <- merge(d, fert, by=key, all.x=TRUE)
	d <- merge(d, weed, by=key, all.x=TRUE)
	d$weeding_times <- as.integer(d$weeding_times)
	d$weeding_times[is.na(d$weeding_times)] <- 0L
	d$weeding_done <- d$weeding_times > 0
	d$weeding_method <- ifelse(d$weeding_done, "manual", "none")
	d$herbicide_used <- d$treatment == "BS"
	d$herbicide_product <- ifelse(d$herbicide_used, "glyphosate", "none")
	d$herbicide_times <- ifelse(d$herbicide_used, 1L, 0L)
	d$herbicide_dates <- ifelse(d$herbicide_used, "2021-05-17", NA)

	# mineral: 1500 kg/ha/year of 14-4-26; organic: 4500 kg/ha/year of 7-5-7 (12 x 100 or 300 g per plant)
	organic <- d$treatment %in% c("OL", "OG")
	d$fertilizer_used <- !organic
	d$fertilizer_type <- ifelse(organic, "none", "NPK")
	d$fertilizer_amount <- ifelse(organic, 0, 1500)
	d$fertilizer_date <- ifelse(organic, NA, d$applied)
	d$N_fertilizer <- ifelse(organic, 0, 1500 * 0.14)
	d$P_fertilizer <- ifelse(organic, 0, 1500 * 0.04 / 2.29)
	d$K_fertilizer <- ifelse(organic, 0, 1500 * 0.26 / 1.2051)
	d$OM_used <- organic
	d$OM_type <- ifelse(organic, "unknown", "none")
	d$OM_amount <- ifelse(organic, 4500, 0)
	d$OM_date <- ifelse(organic, d$applied, NA)
	d$N_organic <- ifelse(organic, 4500 * 0.07, 0)
	d$P_organic <- ifelse(organic, 4500 * 0.05 / 2.29, 0)
	d$K_organic <- ifelse(organic, 4500 * 0.07 / 1.2051, 0)
	d$applied <- NULL

	d$cover_crop <- c(BS="none", OL="Arachis repens", ML="Arachis repens", OG="brachiaria", MG="brachiaria")[d$treatment]
	d$cover_crop_used <- d$cover_crop != "none"

	d$trial_id <- "Neufchateau_2021"
	d$country <- "Guadeloupe"
	d$adm1 <- "Basse-Terre"
	d$adm2 <- "Capesterre-Belle-Eau"
	d$location <- "Neufchâteau"
	# CIRAD Neufchâteau research station
	d$longitude <- -61.6029
	d$latitude <- 16.0808
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$geo_uncertainty <- 500
	d$soil_type <- "Andosol"
	d$crop <- "banana"
	d$variety <- "CIRAD 925"
	d$plant_density <- 1250
	d$yield_part <- "fruit"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	## long table: banana growth
	r3g$ratoon_number <- 0L
	r4g$ratoon_number <- 1L
	r5g$ratoon_number <- 2L
	rg <- carobiner::bindr(r3g, r4g, r5g)
	d4 <- data.frame(
		plant_id = rg$Banana_ID,
		ratoon_number = rg$ratoon_number,
		date = as.character(as.Date(rg$Date)),
		stem_girth_10 = rg$Circ10,
		LAI = rg$LAI,
		leaf_N = rg$Leaf_N_content * 10,
		leaf_C = rg$Leaf_C_content * 10
	)
	i <- which(d4$stem_girth_10 == 0)
	d4$stem_girth_10[i] <- d4$LAI[i] <- NA
	d5 <- data.frame(
		plant_id = rf$Banana_ID,
		ratoon_number = rf$ratoon_number,
		date = as.character(as.Date(rf$Flowering_date)),
		growth_stage = "flowering",
		stem_girth_10 = rf$C10,
		stem_girth_100 = rf$C100
	)
	d4 <- carobiner::bindr(d4, d5)
	d4 <- d4[rowSums(!is.na(d4[, c("stem_girth_10", "stem_girth_100", "leaf_N")])) > 0, ]
	d4 <- merge(d[, c("plot_id", "plant_id", "ratoon_number")], d4, by=c("plant_id", "ratoon_number"))

	## cover crop and weeds, per plot
	weeds <- r6$Species_type == "Weeds"
	d6 <- data.frame(
		plot_id = gsub(" ", "", r6$Plot),
		date = as.character(as.Date(r6$Date)),
		cover_crop_part = ifelse(weeds, NA, ifelse(grepl("Senescent", r6$Species_type), "senescent", ifelse(r6$Species_type == "Roots", "roots", "green"))),
		cover_crop_dmy = ifelse(weeds, NA, r6$Biomass_kg_ha),
		cover_crop_N = ifelse(weeds, NA, r6$N_content * 10),
		cover_crop_C = ifelse(weeds, NA, r6$C_content * 10),
		dmy_weeds = ifelse(weeds, r6$Biomass_kg_ha, NA),
		weed_N = ifelse(weeds, r6$N_content * 10, NA),
		weed_C = ifelse(weeds, r6$C_content * 10, NA)
	)
	d6 <- d6[which(r6$Biomass_kg_ha >= 0), ]

	## soil, per plot
	d7 <- data.frame(
		plot_id = gsub(" ", "", r7$Plot),
		date = as.character(as.Date(r7$Date)),
		soil_position = r7$Location,
		depth_top = r7$Soil_Depth - 30,
		depth_bottom = r7$Soil_Depth,
		soil_NO3 = r7$NO3_mg_kg,
		soil_NH4 = r7$NH4_mg_kg,
		soil_N_min_total = r7$N_kg_ha,
		soil_GWC = r7$Soil_Water_Content,
		soil_SWC = r7$Soil_Water_Storage_mm,
		soil_bd = 0.8,       # NO3_kg_ha / NO3_mg_kg is 2.4 in all rows
		soil_N_total = r7$Total_N_Content * 10000,
		soil_C_total = r7$Total_C_Content
	)
	long <- carobiner::bindr(d4, d6, d7)
	long$trial_id <- "Neufchateau_2021"

	## weather
	wth <- data.frame(
		station_id = "Neufchateau",
		station_name = "Neufchâteau",
		country = "Guadeloupe",
		location = "Neufchâteau",
		longitude = -61.6029,
		latitude = 16.0808,
		geo_from_source = FALSE,
		date = as.character(as.Date(r1$Date)),
		prec = r1$Rain,
		tmin = r1$Min_Temp,
		tmax = r1$Max_Temp,
		wspd = as.numeric(r1$Wind),
		srad = r1$Global_Radiation * 1000   # MJ to kJ
	)

	soilmeta <- data.frame(variable=c("soil_N_total", "soil_C_total"), method="dry combustion (Dumas)")

	carobiner::write_files(path, meta, d, long=long, wth=wth, var_meta=soilmeta, issues=issues, notes=notes)
}
