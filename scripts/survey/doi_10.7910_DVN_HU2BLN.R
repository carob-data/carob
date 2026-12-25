# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop (ha) (checked: field_size is the size of the field that has the crop) (as in doi_10.7910_DVN_HE6CEM)
# slope_class: slope of the field as a class (checked: land_slope is in degrees) (as in doi_10.7910_DVN_CBYBOU)
# crop_manager: person(s) that manage the field (as in doi_10.25502_6W1Q-XJ07_D)
# farm_sector: land reform sector of the farm in Zimbabwe (communal, A1, old resettlement, small scale commercial) (checked: land_tenure, farm_type)
# natural_region: agro-ecological zone in Zimbabwe (I is the wettest; V is the driest) (checked: ecoregion variables)
# icm_practices: integrated crop management practices that the household uses for beans
# postharvest_practices: drying, grading, storage and grain protection methods that the household uses for beans
# trainings: subjects of the trainings received in the past year (as in doi_10.25502_14m8-cs44_d)
# farmer_group: is a household member active in a farmer, community or other organization? (as in doi_10.7910_DVN_HE6CEM)
# hh_assets: goods owned by the household (as in doi_10.25502_ckxj-2t51_d)
# farm_equipment: farm equipment owned by the household
# road_distance: distance from the household to the main tarmac road (km)
# town_distance: distance from the household to the nearest town (km)

## NEW VALUES
# animal: ox, cow, calf (as in hdl_11529_10548214)

carob_script <- function(path) {

"
Bean technology adoption and its impact on smallholder farmers' productivity, bean consumption; and food security data, Zimbabwe

This data was derived from the 2018 nationwide endline survey of a project that evaluated the adoption and impact of improved bean varieties in Zimbabwe. The country, a PABRA member, was a flagship for a 2014 initiative aimed at enhancing food security and incomes through bean research. The endline survey was implemented as an activity of the flagship initiative funded by Swiss Agency for Development and Cooperation (SDC) and Global Affairs Canada (formerly Canadian International Development Agency [CIDA]) through the Pan-Africa Bean Research Alliance (PABRA)/CIAT and the Southern Africa Bean Research Network (SABRN). The dataset was analyzed to determine the degree of influence project interventions had on bean production, the utilization of promoted technologies, and overall household welfare. Furthermore, the collection aimed to derive lessons on the efficacy and underlying reasons for the outcomes of various interventions.

The data originate from a panel of households established in 2016, enabling a longitudinal analysis that accounts for time-invariant unobservable household characteristics. The dataset includes household, plot, and village-level information organized in modules: 1) Household & Location: (identification, Demographics, assets, and social networks), 2) Agricultural Practices (Bean varieties, cultivation methods, inputs, and harvests), 3) Land holding and utilization, 4) Field level data on bean area, production in previous cropping seasons 5) bean variety identification sample collection, 6) Institutional Access (Credit and agricultural services), 7) Post-Harvest & Markets (Bean utilization and marketing); 8) Non-chemical bean management strategies and post-harvest handling (ICM/IPM); 9) farmer preferences; 10) Food Security (variety Trait preferences and food security indicators) and 11) Income from others/none agriculture to your household. The data are organized into 19 separate files, each of which contains a common unique household identifier (hhid) that can be used to merge them. Additional information was also collected at community level through focus group discussions, used to assess the extent of spillover effects by profiling direct and indirect intervention communities. By collecting data from the same households and communities, we aimed to address potential unobservable effects assumed to be fixed over the three years.
"

issues <- "
	The size of the bean field is often the size of a much larger field or farm. The area planted with beans is in another table, by household and season.
	Yield and the other rates use the area planted with beans. They are NA if it is missing, or if it is not equal to the sum of two or more fields.
	It is not known which product was used as 'top dressing' (ammonium nitrate is common in Zimbabwe): N_fertilizer is NA if it was used.
	Compound D is 7% N and 14% P2O5 in Zimbabwe. The K2O content is reported as 7 or 8%: K_fertilizer is NA if it was used.
	The unit of the price in the bean sales is not clear (USD per kg, per unit, or in total). Only prices up to 5 USD for sales in kg were used.
	Ox-carts and 5 liter tins have no known weight: OM_amount and fertilizer_amount are NA for these.
	For some fields a part of the beans was harvested fresh. yield is the dry grain only.
	Field 1 of 1 household has two records with input use; the first was used.
	The household head is not in the roster for some households.
	The coordinates are for the district.
"

notes <- "
	Records are for bean fields in the major bean season of the household; and for each other crop and season (for beans in the other season there is no harvest).
	Households without crop records are also included.
	yield set to NA if above 15000 (cereals), 8000 (pulses) or 60000 kg/ha (potato).
	These have a harvest (kg) of: common bean 2500, 2500, 400, 338, 8100; groundnut 4800, 350, 500, 8100, 40; bambara groundnut 50; pea 3250.
	And: maize 4700, 5000, 18000, 25000, 1500, 400, and 1000 ton (hhid 118); wheat 25000, 1000, 600, 500; sorghum 2500; potato 7500.
	crop_area set to NA for areas below 40 m2 and for 200 ha of beans on a field of 0.3 ha (hhid 605).
	Fertilizer above 3000 kg/ha (hhid 398) and manure above 50000 kg/ha (2000 kg for hhid 400, 1000 ton for hhid 601) set to NA.
	The size of the field is more than 5 times the area planted with beans for about 100 households. The seed rate is then 5 kg/ha with the field size, and about 100 kg/ha with the area planted.
	season: summer is December 2017 to April 2018; winter is March to August 2018; spring is August to November 2018 (most of these crops were not harvested yet: no yield).
	planting_date is the reported month for the bean fields. For the other crops it is the year in which the season starts.
	Units: a 20 liter bucket is 16.9 kg of beans (The Herald, https://www.herald.co.zw/?p=127458).
	A 20 liter bucket is 16.7 kg of maize or 18 kg of sorghum (Tanzania National Bureau of Statistics, non-standard units 2022-23). yield is NA for other crops in buckets or crates.
	Yields are air-dried weights for the grain crops, and fresh weights for vegetables, roots and fruits. Yield is 0 if a harvest of 0 is reported.
	Fertilizer, manure, pesticides, labour and seed are only known for the bean fields.
	N and P in compound D: 7% N and 14% P2O5 (https://zimbohacks.blogspot.com/2021/09/maize-and-fertilizers.html). terminag has 10-20-10, which is not used here.
	fertilizer amounts are NA if the price would be below 0.1 or above 5 USD/kg, as then the unit or amount is wrong.
	fertilizer_cost and pesticide costs are 0 if not used, or if the farmer did not pay.
	plot_labour and weeding_labour are the number of persons times the number of days. The median length of a working day for family members is 5 hours.
	crop_amount_sold is for the household; not for the field. crop_price that is more than 4 times above or below the median of the crop was set to NA.
	previous_crop is the crop, or other bean variety, that was replaced by this bean variety.
	Coordinates of Chirumhanzu were those of Kwekwe; replaced with those of Mvuma town.
	diet_diversity is the number of 12 food groups eaten on the day before the interview (questions o3 to o14).
	sex, age, civil_status and education are for the household head.
	Not processed: names of respondents, hours of work per day, wages, harvested fraction that is fresh, use of the harvest, buyers and markets, transport costs.
	Not processed: ratings of variety traits, reasons for adoption, seed prices and packs, pesticide amounts (no active ingredient), food security questions, meals, income amounts.
"

	uri <- "doi:10.7910/DVN/HU2BLN"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "AGRITEX;DRSS;CIAT",
		publication = NA,
		project = "PABRA",
		carob_date = "2026-02-26",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	files <- c(field = "Bean fields production and harvest.dta", variety = "Part E- plot level varieties data.dta", fert = "chemical fertilizer use.dta", input = "Input use on bean fields.dta", labour = "Labour on bean fields.dta", crops = "Crops grown.dta", cropped = "Cropped area-all crops.dta", land = "Land ownership.dta", roster = "HH roster_an.dta", hh = "ZIMBABWE-2018-HH-IMPACT-SURVEY_an.dta", seed = "Seed types and sources.dta", sales = "Bean sale transactions.dta", income = "Off-farm Income.dta", icm = "IPM&ICM management strategies.dta", post = "Post harvest handling.dta", train = "Trainings attended.dta")
	r <- lapply(files, \(f) {
		x <- carobiner::read.dta(ff[basename(ff) == f], encoding = "latin1")
		# many labels start with white space
		x[] <- lapply(x, \(v) if (is.factor(v) || is.character(v)) trimws(as.character(v)) else v)
		x
	})

	acre <- 0.404686
	joinall <- function(x) paste(sort(unique(x[!is.na(x) & x != ""])), collapse = ";")

	## area by household, season and crop. Also for beans; but these have no harvest
	r7 <- r$crops
	r7 <- r7[which(r7$crop_name != "Beans" | r7$d02_42 == "Yes"), ]
	crop <- carobiner::replace_values(tolower(r7$crop_name),
		c("bambara nuts", "beans", "buternut", "butternuts", "butternuts and covo", "butternuts, carrots", "cabbages", "carrots", "chilli", "chilly", "tabasco chilli", "covo", "covo leaf veg", "leaf vegetables covo", "groundnuts", "irish potatoes", "potatoes", "king onions", "onions", "leaf veg", "leaf vegetables", "leafy vegetabbles", "leafy vegetable", "leafy vegetables", "vegetables", "melons", "paprika", "peas", "peas, carrots", "rape", "rape and covo", "soya bean", "sweet cabbage", "sweet potatoes", "tomatoe", "tomatoes", "water melon", "water melons", ""),
		c("bambara groundnut", "common bean", "winter squash", "winter squash", "winter squash;kale", "winter squash;carrot", "cabbage", "carrot", "chili pepper", "chili pepper", "chili pepper", "kale", "kale", "kale", "groundnut", "potato", "potato", "onion", "onion", "vegetable", "vegetable", "vegetable", "vegetable", "vegetable", "vegetable", "melon", "chili pepper", "pea", "pea;carrot", "rapeseed", "rapeseed;kale", "soybean", "cabbage", "sweetpotato", "tomato", "tomato", "watermelon", "watermelon", "unknown"))
	season <- c("summer", "winter", "spring")

	# 20 liter bucket: maize and sorghum (NBS, Tanzania). The harvest of other crops in buckets, crates or tins is not used
	kg7 <- c(KG = 1, `Bag (50 kg)` = 50, `Bag (90 kg)` = 90, Ton = 1000)[r7$d_unit]
	bucket <- which(r7$d_unit == "20 liter bucket")
	kg7[bucket] <- c(maize = 16.7, sorghum = 18)[crop[bucket]]
	d7 <- data.frame(
		hhid = as.character(r7$hhid),
		season = season[r7$season],
		crop = crop,
		crop_area = r7$d_area * ifelse(r7$d_areaunit == "Acre", acre, 1),
		harvest = r7$d_qty * kg7,
		crop_amount_sold = r7$d_qtysold * kg7
	)
	d7$harvest[which(r7$d_qty == 0)] <- 0
	d7$crop_amount_sold[which(r7$d_qtysold == 0)] <- 0
	# not harvested yet
	d7$harvest[r7$season == 3 & !(r7$season3hvt %in% "Yes")] <- NA
	d7$crop_price <- ifelse(d7$crop_amount_sold > 0, r7$d_inc / d7$crop_amount_sold, NA)
	# 200 ha of beans on a field of 0.3 ha; and areas of 0 to 25 m2
	d7$crop_area[which(d7$crop_area > 100 | d7$crop_area < 0.004)] <- NA
	# 1000 ton of maize on 0.25 ha
	d7[which(d7$harvest > 5e5), c("harvest", "crop_amount_sold")] <- NA

	## bean fields, in the major bean season of the household
	r1 <- r$field
	i <- match(r1$hhid, r$hh$hhid)
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		field_id = as.character(r1$e5),
		season = ifelse(grepl("SUMMER", r$hh$e0[i]), "summer", "winter"),
		crop = "common bean",
		field_size = r1$e81 * ifelse(r1$e81unit == "Acre", acre, 1),
		crop_manager = tolower(ifelse(r1$e7 == "Other (specify)", r1$oth_e7, r1$e7)),
		slope_class = tolower(r1$e91),
		soil_texture = carobiner::replace_values(r1$e92, c("Clay (clay loam)", "Sandy-loam", "Sand", "Other, specify"), c("clay loam", "sandy loam", "sand", "unknown")),
		soil_type = ifelse(r1$oth_e92 == "", NA, sub("aluvium", "alluvium", sub("^[.]", "", tolower(r1$oth_e92)))),
		land_tenure = tolower(ifelse(r1$e93 == "Other (sp)", r1$oth_e93, r1$e93)),
		irrigated = r1$e106 == "Yes",
		intercropped = r1$e10 == "Yes",
		planting_date = format(as.Date(paste("1", r1$e104), "%d %B %Y"), "%Y-%m"),
		# 16.9 kg for a bucket of sugar beans
		harvest = r1$h04 * c(KG = 1, `20 liter bucket` = 16.9, `5 liter bucket` = 16.9 / 4, `Bag (50 kg)` = 50, `Bag (90 kg)` = 90, Ton = 1000)[r1$h04_unit]
	)
	d1$field_size[which(d1$field_size == 0)] <- NA
	# no dry beans: 0 if there was also no fresh harvest
	d1$harvest[which(r1$h04 == 0)] <- 0
	d1$harvest[which(r1$h04 == 0 & r1$h01 == "Yes")] <- NA

	# area planted with beans
	beans <- d7[d7$crop == "common bean", c("hhid", "season", "crop_area")]
	d1 <- merge(d1, beans, by = c("hhid", "season"), all.x = TRUE)
	n <- ave(d1$field_size, d1$hhid, FUN = length)
	total <- ave(d1$field_size, d1$hhid, FUN = sum)
	d1$crop_area <- ifelse(n == 1, d1$crop_area, ifelse(abs(total / d1$crop_area - 1) < 0.05, d1$field_size, NA))

	## varieties
	r2 <- r$variety
	r2$type <- c(Improved = "improved", `Land race` = "landrace")[r2$e15_1]
	r2$previous <- ifelse(r2$e15_3 == "Yes, a different local variety", "Beans", ifelse(grepl("Fruits", r2$e15_4), r2$oth_e15_4, r2$e15_4))
	r2$previous <- carobiner::replace_values(tolower(r2$previous), c("beans", "groundnuts", "soya bean", "irish potatoes", "potatoes", "tomatoes", "leaf vegetables", "covo", "brassica sp", "vegetables", "sweet potatoes", "bambara nuts"), c("common bean", "groundnut", "soybean", "potato", "potato", "tomato", "vegetable", "kale", "vegetable", "vegetable", "sweetpotato", "bambara groundnut"), must_have = FALSE)
	key <- list(hhid = as.character(r2$hhid), field_id = as.character(r2$e5))
	d2 <- aggregate(list(seed = r2$e13_1), key, sum)
	d2 <- merge(d2, aggregate(list(variety = r2$variety_name, variety_type = r2$type, previous_crop = r2$previous), key, joinall), by = c("hhid", "field_id"))
	d2[d2 == ""] <- NA

	## fertilizer
	r5 <- r$fert
	type <- r5$e16
	other <- type == "Others specify2"
	type[other] <- carobiner::replace_values(tolower(r5$e16_oth1[other]),
		c("compound l", "coumpound l", "fertilizer l", "compound s", "compound c", "manure", "cattle manure", "castle manure", "cow manure", "none", "o", "0", "999", "pesticide rogor"),
		c("L-compound", "L-compound", "L-compound", "S-compound", "C-compound", "manure", "manure", "manure", "manure", "none", "none", "none", "none", "none"))
	type <- carobiner::replace_values(type, c("Compound D (Basal)", "Top dressing", "Lime"), c("D-compound", "unknown", "lime"), must_have = FALSE)
	f <- data.frame(
		hhid = as.character(r5$hhid),
		field_id = as.character(r5$field_id),
		type = type,
		kg = r5$e17_qty * c(Kg = 1, Gram = 0.001, `Bag (50kg)` = 50, `Bag (90kg)` = 90, `Tin (20kg)` = 20, Ton = 1000)[r5$e17_unit],
		cost = r5$e17_cost
	)
	f <- f[!(f$type %in% c("none", "manure")) & !(f$type == "unknown" & f$kg %in% 0), ]
	# less than 0.1 USD/kg or more than 5 USD/kg: the unit or the amount is wrong
	price <- f$cost / f$kg
	f$kg[which((price > 0 & price < 0.1) | price > 5)] <- NA
	# N and P, in the fraction of the product. For L, S and C from terminag. P for a top dressing is 0
	f$N <- f$kg * c(`D-compound` = 0.07, `L-compound` = 0.05, `S-compound` = 0.08, `C-compound` = 0.07, urea = 0.46, unknown = NA, lime = 0)[f$type]
	f$P <- f$kg * c(`D-compound` = 0.0611, `L-compound` = 0.17 / 2.29, `S-compound` = 0.21 / 2.29, `C-compound` = 0.09156, urea = 0, unknown = 0, lime = 0)[f$type]
	f$lime <- ifelse(f$type == "lime", f$kg, 0)
	f$kg[f$type == "lime"] <- 0
	key <- f[c("hhid", "field_id")]
	d3 <- aggregate(f[c("kg", "N", "P", "lime", "cost")], key, sum)
	d3 <- merge(d3, aggregate(list(fertilizer_type = f$type), key, joinall), by = c("hhid", "field_id"))

	## organic matter, pesticides. Costs are the total for the field
	r9 <- r$input
	r9 <- r9[!is.na(r9$field_id) & !duplicated(r9[c("hhid", "field_id")]), ]
	d4 <- data.frame(
		hhid = as.character(r9$hhid),
		field_id = as.character(r9$field_id),
		OM_used = r9$e181 == "Yes",
		OM_type = ifelse(r9$e181 == "Yes", "unknown", "none"),
		OM_amount = ifelse(r9$e181 == "No", 0, r9$e18_qty * c(Kg = 1, `Bag (50kg)` = 50, `Bag (90kg)` = 90, `Tin (20kg)` = 20, Ton = 1000)[r9$e18_unit]),
		herbicide_used = r9$e19_0 != "0",
		herbicide_cost = ifelse(r9$e19_0_1 == 1, r9$e19_cost1, 0) + ifelse(r9$e19_0_2 == 1, r9$e19_cost2, 0),
		fungicide_used = r9$e20_qty > 0,
		fungicide_cost = ifelse(r9$e20_qty > 0, r9$e20_cost, 0),
		insecticide_used = r9$e20_2_qty > 0,
		insecticide_cost = ifelse(r9$e20_2_qty > 0, r9$e20_2_cost, 0),
		biocide_used = r9$e20_3_qty > 0
	)
	manure <- paste(r5$hhid, r5$field_id)[type == "manure" & r5$e17_qty > 0]
	i <- paste(d4$hhid, d4$field_id) %in% manure & !d4$OM_used
	d4$OM_used[i] <- TRUE
	d4$OM_type[i] <- "farmyard manure"
	d4$OM_amount[i] <- NA

	## labour, in person-days: number of persons times the number of days. Hired labour is reported in person-days
	r10 <- r$labour
	familydays <- function(tasks) {
		x <- 0
		for (v in tasks) for (p in c("_m", "_f", "_c")) {
			persons <- r10[[paste0(v, "_num", p)]]
			x <- x + ifelse(persons == 0, 0, persons * r10[[paste0(v, "_days", p)]])
		}
		x
	}
	weed1 <- familydays("e24") + r10$e37 + r10$e38
	weed2 <- familydays("e27") + r10$e37_2 + r10$e38_2
	d5 <- data.frame(
		hhid = as.character(r10$hhid),
		field_id = as.character(r10$field_lab_id),
		plot_labour_hh = familydays(c("e21", "e24", "e27", "e30", "e33")),
		plot_labour_hired = rowSums(r10[c("e35", "e36", "e37", "e38", "e37_2", "e38_2", "e39", "e40", "e41", "e42")]),
		weeding_times = (weed1 > 0) + (weed2 > 0),
		weeding_labour = weed1 + weed2
	)
	d5$plot_labour <- d5$plot_labour_hh + d5$plot_labour_hired

	d1 <- merge(d1, d2, by = c("hhid", "field_id"), all.x = TRUE)
	d1 <- merge(d1, d3, by = c("hhid", "field_id"), all.x = TRUE)
	d1 <- merge(d1, d4, by = c("hhid", "field_id"), all.x = TRUE)
	d1 <- merge(d1, d5, by = c("hhid", "field_id"), all.x = TRUE)
	none <- is.na(d1$fertilizer_type)
	d1$fertilizer_type[none] <- "none"
	d1[none, c("kg", "N", "P", "lime", "cost")] <- 0
	d1$fertilizer_used <- !(d1$fertilizer_type %in% c("none", "lime"))
	d1$K_fertilizer <- ifelse(d1$fertilizer_used, NA, 0)
	d1$fertilizer_price <- ifelse(d1$cost > 0 & d1$kg > 0 & d1$lime %in% 0, d1$cost / d1$kg, NA)

	# from the amount for the field to the amount per ha
	d1$fertilizer_amount <- d1$kg / d1$crop_area
	d1$fertilizer_cost <- d1$cost / d1$crop_area
	d1$N_fertilizer <- d1$N / d1$crop_area
	d1$P_fertilizer <- d1$P / d1$crop_area
	d1$seed_rate <- d1$seed / d1$crop_area
	perha <- c("lime", "OM_amount", "herbicide_cost", "fungicide_cost", "insecticide_cost", "weeding_labour")
	d1[perha] <- d1[perha] / d1$crop_area
	d1$kg <- d1$N <- d1$P <- d1$cost <- d1$seed <- NULL
	d1[which(d1$fertilizer_amount > 3000), c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "fertilizer_cost")] <- NA
	d1$OM_amount[which(d1$OM_amount > 50000)] <- NA

	## bean sales
	r11 <- r$sales[r$sales$h19_unit == "KG" & r$sales$h21 <= 5, ]
	i <- match(r11$hhid, r$hh$hhid)
	sales <- aggregate(list(crop_price = r11$h21), list(hhid = as.character(r11$hhid)), mean)
	sold <- data.frame(hhid = as.character(r$hh$hhid), crop_amount_sold = r$hh$h05_2)
	d1 <- merge(d1, sales, by = "hhid", all.x = TRUE)
	d1 <- merge(d1, sold, by = "hhid", all.x = TRUE)

	## the other crops; and beans in the other season
	d7 <- d7[!(d7$crop == "common bean" & paste(d7$hhid, d7$season) %in% paste(d1$hhid, d1$season)), ]
	pmedian <- ave(d7$crop_price, d7$crop, FUN = \(x) median(x, na.rm = TRUE))
	d7$crop_price[which(d7$crop_price > 4 * pmedian | d7$crop_price < pmedian / 4)] <- NA
	# two crops with one area
	i <- grepl(";", d7$crop)
	d7$intercrops <- ifelse(i, sub(".*;", "", d7$crop), NA)
	d7$intercropped <- ifelse(i, TRUE, NA)
	d7$harvest[i] <- NA
	d7$crop <- sub(";.*", "", d7$crop)
	d7$planting_date <- ifelse(d7$season == "summer", "2017", "2018")

	d <- carobiner::bindr(d1, d7)
	d$yield <- d$harvest / d$crop_area
	grains <- c("maize", "sorghum", "pearl millet", "finger millet", "wheat", "rice")
	pulses <- c("common bean", "groundnut", "bambara groundnut", "cowpea", "soybean", "pea")
	d$yield[which(d$yield > ifelse(d$crop %in% grains, 15001, ifelse(d$crop %in% pulses, 8000, 60000)))] <- NA
	d$harvest <- NULL

	## seed sources of beans, by season
	r12 <- r$seed
	source <- carobiner::replace_values(toupper(r12$j11), c("CERTIFIED SEED", "SEED FROM GRAIN MARKET", "UNCERTIFIED SEED FROM COMMUNITY SEED PRODUCERS", "SEED FROM OTHER FARMER", "OWN SEED FROM PREVIOUS HARVEST"), c("certified seed", "grain market", "community seed producer", "other farmer", "own seed"))
	source <- data.frame(hhid = rep(as.character(r12$hhid), 3), season = rep(season, each = nrow(r12)), crop = "common bean", seed_source = rep(source, 3), planted = c(r12$j13_1, r12$j13_2, r12$j13_3))
	source <- source[which(source$planted == 1), ]
	d <- merge(d, aggregate(source["seed_source"], source[c("hhid", "season", "crop")], joinall), by = c("hhid", "season", "crop"), all.x = TRUE)

	## cropped area in each season
	r13 <- r$cropped
	r13$area <- rowSums(r13[paste0("d02_1_", 1:8)], na.rm = TRUE) * ifelse(r13$d02_1unit == "Acre", acre, 1)
	r13$area[which(r13$parcelnum == 0)] <- 0
	r13$area[which(r13$parcelnum > 0 & r13$area == 0)] <- NA
	r13$season <- ifelse(grepl("DECEMBER", r13$season), "summer", ifelse(grepl("MARCH", r13$season), "winter", "spring"))
	d <- merge(d, data.frame(hhid = as.character(r13$hhid), season = r13$season, cropland_used = r13$area), by = c("hhid", "season"), all.x = TRUE)

	## households
	h <- r$hh
	yes <- function(v) h[[v]] == "Yes"
	owned <- function(items) apply(sapply(items, \(v) h[[v]] %in% 1:900), 1, \(i) paste(names(items)[i], collapse = ";"))
	assets <- c(bicycle = "l_38", motorcycle = "l_39", car = "l_40", computer = "l_41", sofa = "l_42", television = "l_43", radio = "l_44", `mobile phone` = "l_45", `solar panel` = "l_46", `water tank` = "l_47", `DVD player` = "l_48", `sewing machine` = "l_49", `milling machine` = "l_50")
	tools <- c(hoe = "l_15", plough = "l_16", sickle = "l_17", `weighing scale` = "l_19", sprayer = "l_20", machete = "l_21", wheelbarrow = "l_22", `ox cart` = "l_23", `treadle pump` = "l_24", `motorized pump` = "l_25", `watering can` = "l_26", tractor = "l_27")
	problems <- c(insects = "e4_1", diseases = "e4_2", drought = "e4_3", `too much rain` = "e4_4")
	d8 <- data.frame(
		hhid = as.character(h$hhid),
		interview_date = as.character(h$a2),
		adm1 = sub("Matebeleland", "Matabeleland", h$prov),
		adm2 = sub("Centenary", "Centenary/ Muzarabani", h$dist),
		adm3 = paste("Ward", h$ward_num),
		farm_sector = c(`Communal (CA)` = "communal", A1 = "A1 resettlement", `Old resettlement (OR)` = "old resettlement", `SSCA- Small sacle commercial area` = "small scale commercial")[h$fs],
		natural_region = h$aez,
		hh_size = h$b01,
		farmer_group = yes("c03"),
		road_distance = h$h11,
		town_distance = h$h12,
		credit_access = yes("k5"),
		housing_quality = paste0("walls: ", tolower(ifelse(h$l06 == "Other (specify)", "other", h$l06)), "; roof: ", tolower(ifelse(h$l07 == "Other (specify)", "other", h$l07))),
		electricity = yes("l09"),
		water_source = tolower(ifelse(h$l11 == "Other (specify)", sub("Aqcifer", "Aquifer", sub("Sping", "Spring", h$oth_l11)), h$l11)),
		sanitation = tolower(h$l13),
		hh_assets = owned(assets),
		farm_equipment = owned(tools),
		# household dietary diversity score: 12 food groups, for the day before the interview
		diet_diversity = rowSums(h[paste0("o", 3:14)] == "Yes"),
		diet_diversity_metric = "HDDS"
	)
	constraint <- apply(sapply(problems, \(v) h[[v]] %in% "Yes"), 1, \(i) paste(names(problems)[i], collapse = ";"))
	constraint <- data.frame(hhid = as.character(h$hhid), season = ifelse(grepl("SUMMER", h$e0), "summer", "winter"), crop = "common bean", season_constraint = ifelse(is.na(h$e4_1), NA, constraint), drought = h$e4_3 == "Yes")
	constraint$drought[which(h$e4_3 != "Yes" & h$e4_3 != "No")] <- NA
	d <- merge(d, constraint, by = c("hhid", "season", "crop"), all.x = TRUE)

	r14 <- r$roster
	head <- r14[r14$b12 == "Household head", ]
	head <- head[!(head$hhid %in% head$hhid[duplicated(head$hhid)]), ]
	head <- data.frame(
		hhid = as.character(head$hhid),
		sex = head$b11,
		age = head$b14,
		civil_status = tolower(ifelse(head$b13 == "Other (specify)", NA, head$b13)),
		education = tolower(ifelse(head$b15 == "Other specify", head$oth_b15, head$b15)),
		education_years = head$b16
	)
	members <- aggregate(data.frame(hh_adult_men = r14$b14 >= 18 & r14$b11 == "male", hh_adult_women = r14$b14 >= 18 & r14$b11 == "female", hh_child_5 = r14$b14 < 5, hh_child_18 = r14$b14 < 18, hh_elders = r14$b14 > 65), list(hhid = as.character(r14$hhid)), sum)
	land <- aggregate(list(farmland_owned = r$land$d01_2 * ifelse(r$land$d01_2unit == "Acre", acre, 1)), list(hhid = as.character(r$land$hhid)), sum)

	r15 <- r$income[which(r$income$n_02 == "Yes"), ]
	r15$source <- carobiner::replace_values(r15$incsorce,
		c("Cash Transfers/Gifts from (Friends/Relatives)/ Government /NGOs", "Food Transfers/Gifts from Individuals (Friends/Relatives) /govt/NGOs", "Non-Food In-Kind Transfers/Gifts from Individuals (Friends/Relatives", "Interest or Other Investment Income", "Pension Income", "Income from land rental", "Income from petty trade", "Income from renting agricultural tools", "Income from renting transport animals", "Income from Non-Agric Asset Sales", "Income from Fishing Asset Sales", "Income from other business/trade", "Income from paid labor  (current year)"),
		c("cash transfers", "food transfers", "in-kind transfers", "investments", "pension", "land rental", "petty trade", "renting tools", "renting transport animals", "sale of assets", "sale of fishing assets", "business", "paid labour"))
	r16 <- r$icm[which(r$icm$f03 == "Yes"), ]
	r16$practice <- carobiner::replace_values(r16$f01, c("Herbicides", "Rhizobium (Nitrogen fixation", "Verm- composite (low cost fertiliser", "Applying organic/green manure", "Apron Star", "Adjusting planting dates to adapt to climatic variability", "Conservation agriculture"), c("herbicides", "rhizobium", "vermicompost", "organic or green manure", "Apron Star seed treatment", "adjusted planting date", "conservation agriculture"))
	r17 <- r$post[which(r$post$f09 == "Yes"), ]
	r17$practice <- carobiner::replace_values(r17$f07, c("Solar drying beans", "Sun drying", "Field drying", "Grading", "Plastic storage facilities", "Poly propylene bags", "Pic bags (Hermetic bags)", "Metallic silos", "Granaries", "Storing grain in Living rooms", "Grain protected insecticides", "Organic insecticides (e.g Ash,", "Botanicals eg Eucalyptus, lantana", "Processing (i.e. transform beans into an new product)"), c("solar dryer", "sun drying", "field drying", "grading", "plastic storage", "polypropylene bags", "hermetic bags", "metal silo", "granary", "storage in living room", "storage insecticide", "organic insecticide", "botanicals", "processing"))
	r18 <- r$train
	r18$subject <- ifelse(r18$k4_1 == "other specify", r18$k4_1_oth1, r18$k4_1)
	r18$subject <- gsub("[;,]", "", sub(", .*", "", tolower(gsub("[[:space:]]+", " ", r18$subject))))
	r18$subject[r18$subject %in% c("none", "999", "")] <- NA

	d <- merge(d, d8, by = "hhid", all = TRUE)
	d <- merge(d, head, by = "hhid", all.x = TRUE)
	d <- merge(d, members, by = "hhid", all.x = TRUE)
	d <- merge(d, land, by = "hhid", all.x = TRUE)
	d <- merge(d, aggregate(list(hh_income_source = r15$source), list(hhid = as.character(r15$hhid)), joinall), by = "hhid", all.x = TRUE)
	d <- merge(d, aggregate(list(icm_practices = r16$practice), list(hhid = as.character(r16$hhid)), joinall), by = "hhid", all.x = TRUE)
	d <- merge(d, aggregate(list(postharvest_practices = r17$practice), list(hhid = as.character(r17$hhid)), joinall), by = "hhid", all.x = TRUE)
	d <- merge(d, aggregate(list(trainings = r18$subject), list(hhid = as.character(r18$hhid)), joinall), by = "hhid", all.x = TRUE)
	# all households were asked these questions
	v <- c("icm_practices", "postharvest_practices", "trainings", "hh_income_source", "hh_assets", "farm_equipment")
	d[v] <- lapply(d[v], \(x) ifelse(is.na(x) | x == "", "none", x))
	d$season_constraint[which(d$season_constraint == "")] <- "none"

	geo <- data.frame(
		adm2 = c("Nyanga", "Mberengwa", "Chipinge", "Chimanimani", "Guruve", "Centenary/ Muzarabani", "Marondera", "Uzumba Maramba Pfungwe", "Mwenezi", "Lupane", "Binga", "Insiza", "Gokwe South", "Kwekwe", "Chirumhanzu", "Shurugwi"),
		longitude = c(32.7403, 29.9180, 32.6195, 32.8730, 30.7033, 31.1163, 31.5461, 31.9100, 30.7270, 27.7591, 27.3390, 29.1890, 28.9220, 29.8220, 30.5283, 29.9761),
		latitude = c(-18.2180, -20.4780, -20.1936, -19.8033, -16.6608, -16.7290, -18.1879, -17.2270, -21.4190, -18.9300, -17.6220, -19.7810, -18.2040, -18.9240, -19.2792, -19.6767)
	)
	d <- merge(d, geo, by = "adm2", all.x = TRUE)
	d$geo_source <- ifelse(d$adm2 == "Chirumhanzu", "GeoNames, Mvuma town", "source not recorded")
	d$geo_uncertainty <- 60000
	d$geo_from_source <- FALSE

	# groundnuts are unshelled
	d$yield_part <- NA
	d$yield_part[d$crop %in% grains] <- "grain"
	d$yield_part[d$crop %in% c(pulses, "sunflower", "cotton")] <- "seed"
	d$yield_part[d$crop == "groundnut"] <- "pod"
	d$yield_part[d$crop == "carrot" | d$crop == "sweetpotato"] <- "roots"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop == "onion" | d$crop == "garlic"] <- "bulbs"
	d$yield_part[d$crop %in% c("tomato", "winter squash", "watermelon", "melon", "chili pepper", "okra")] <- "fruit"
	# rape is a leaf vegetable in Zimbabwe
	d$yield_part[d$crop %in% c("cabbage", "vegetable", "tobacco", "kale", "rapeseed")] <- "leaves"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_isfresh <- TRUE

	d$country <- "Zimbabwe"
	d$currency <- "USD"
	d$survey_year <- 2018L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# one survey with the same questions for all households
	d$trial_id <- "1"

	## livestock
	animals <- c(l_28 = "cow", l_29 = "cattle", l_30 = "calf", l_31 = "ox", l_32 = "goat", l_33 = "sheep", l_34 = "pig", l_35 = "rabbit", l_36_1 = "chicken", l_36_2 = "chicken", l_36_3 = "duck", l_36_4 = "turkey", l_36_5 = "guinea fowl", l_36_6 = "japanese quail", l_37 = "donkey")
	long <- data.frame(
		hhid = rep(as.character(h$hhid), length(animals)),
		animal = rep(animals, each = nrow(h)),
		heads = unlist(h[names(animals)])
	)
	# broilers or layers, and free range ("road runner") chicken
	long <- aggregate(long["heads"], long[c("hhid", "animal")], sum)
	long <- long[long$heads > 0, ]

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
