# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# yield_loss_storm (numeric, %): share of the harvest that was lost because of a storm or typhoon, as reported by the farmer

## NEW VALUES
# crop: langsat

carob_script <- function(path) {

"
Dataset for: Agricultural Resilience through roots and tubers in typhoon prone regions in Philippines

Root and tuber crops (RTC) play an important role in diverse Asian agri-food systems and contribute to the household resilience which is the capacity to recover from shocks and stressors, including the ones related to climate change and increasingly frequent extreme whether events like typhoons. The dataset was collected with the objective to perform a quantitative assessment of the contribution of RTCs for enhanced resilience and disaster recovery after typhoons. Data collection was implemented after the super typhoon Ompong hit the Philippines in September 2018. The information collected was divided in seven sections: (0) Location information and consent, (B) Household roster: socio-demograpghic characteristics, (C) Household characteristics and economic activity, (D) Farm characteristics, (E) Typhoon characteristics, (F) Typhoon response: inmediate resilience strategies, and (G) Typhoon response: General strategies.
"

	issues <- "
	The plot area is for 2018. The 2017 yield assumes that the same area was planted.
	The names of crops with code 44 and 45 are not given; these records were removed.
	It is not said if the price is for 2017 or 2018; it is only used for 2017.
"

	notes <- "
	Two records for each crop on a plot: 2017 (a normal year) and 2018 (after typhoon Ompong in September).
	Only crops that were in the field when the typhoon hit are included.
	Yield is the reported harvest divided by the planted area. Sacks have the weight given for each record.
	Yield is NA for areas below 100 m2 (30% of the records), because it varies from 0 to 600 t/ha.
	Harvests of 0 in 2018 are yield 0, because the survey is about crop loss. Crops 'not yet harvested' are NA.
	Harvests of 0 in 2017 are NA. Other yields below 50 kg/ha are NA, and maize above 20 t/ha (1 record).
	Harvests in pieces or bundles, or without a unit, have yield NA.
	The province is from the municipality; one household has different codes in the tables.
	Income is the sum of farm, off-farm and remittances.
	NOT PROCESSED: slope of the land (codes not explained), assets, housing, savings, food security, typhoon response.
	MISSING: planting and harvest dates, varieties, fertilizer and other inputs.
"

	uri <- "doi:10.21223/FP47JO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; DENR",
		publication = NA,
		project = "INREMP",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;yield_loss_storm",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 70
	)

	f <- ff[basename(ff) == "DataSet_Typhoon Philippines.xlsx"]
	codes <- carobiner::read.excel(f, sheet="Codes")
	r0 <- carobiner::read.excel(f, sheet="Section 0")
	rB <- carobiner::read.excel(f, sheet="Section B")
	rC <- carobiner::read.excel(f, sheet="Section C")
	rD <- carobiner::read.excel(f, sheet="Section D", col_types="text", na=c("", "NA", "o"))

	geo <- data.frame(
		adm2 = c("Conner", "Kabugao", "Tanudan", "Tabuk", "Pinukpuk"),
		adm1 = c("Apayao", "Apayao", "Kalinga", "Kalinga", "Kalinga"),
		latitude = c(17.798, 18.021, 17.283, 17.419, 17.615),
		longitude = c(121.334, 121.186, 121.246, 121.444, 121.375)
	)

	hh <- data.frame(
		hhid = as.character(r0$HH_uniqueID),
		country = "Philippines",
		## in the order of the codes
		adm2 = c("Conner", "Kabugao", "Tanudan", "Tabuk", "Pinukpuk")[as.integer(r0[["0.4"]])],
		location = codes$Barangay[as.integer(r0[["0.5"]])],
		interview_date = "2019-01"
	)
	hh <- merge(hh, geo, by="adm2", all.x=TRUE)
	hh$geo_from_source <- FALSE
	hh$geo_uncertainty <- 20000
	hh$geo_source <- "LLM memory"

	hhB <- data.frame(
		hhid = as.character(rB$HH_uniqueID),
		hh_size = as.integer(rB[["B.1"]]),
		sex = c("male", "female")[as.integer(rB[["B.2.2"]])],
		age = as.numeric(rB[["B.2.3"]]),
		civil_status = c("married", "single", "widowed", "separated")[as.integer(rB[["B.2.4"]])],
		## 0 is "cannot read and/or write"
		education = c("none", "primary", "secondary", "college", "vocational", "postgraduate")[as.integer(rB[["B.2.5"]]) + 1],
		education_years = as.numeric(rB[["B.2.5.1"]]),
		occupation = c("farming", "wage labour", "business", "student", "housekeeping", "other")[as.integer(rB[["B.2.6.1"]])]
	)

	hh <- merge(hh, hhB, by="hhid", all.x=TRUE)
	## farm, off-farm and remittances; an empty value for one of them means none
	income <- rbind(
		data.frame(hhid=as.character(rC$HH_uniqueID), survey_year=2017L,
			hh_income=ifelse(is.na(rC[["C.1.1"]]), NA, rowSums(rC[c("C.1.1", "C.1.2", "C.1.3")], na.rm=TRUE))),
		data.frame(hhid=as.character(rC$HH_uniqueID), survey_year=2018L,
			hh_income=ifelse(is.na(rC[["C.2.1"]]), NA, rowSums(rC[c("C.2.1", "C.2.2", "C.2.3")], na.rm=TRUE)))
	)

	## Section D has 10 blocks of 24 columns, one for each crop on a plot. Some of the
	## column names are repeated or wrong, but the order of the columns is always the same
	names(rD) <- paste0("v", 1:ncol(rD))
	blocks <- lapply(0:9, \(i) {
		x <- rD[, c(1, 1:24 + 8 + i * 24)]
		names(x) <- c("hhid", "plot_id", "crop", "crop_other", "sharecropping", "distance", "slope", "area",
			"harvest17", "unit17", "kg", "kg_sack", "share_sold", "price", "price_unit", "lost", "harvest18", "unit18",
			"not_harvested", "flooded", "early", "early_all", "price18", "other_factor", "factors")
		x
	})
	r <- do.call(rbind, blocks)
	r <- r[!is.na(r$crop), ]
	## one record was entered twice
	r <- unique(r)

	crops <- c("rice", "maize", "abacá", "banana", "cocoa", "cassava", "coconut", "coffee", "garlic;onion", "legume", "mango",
		"oil palm", "papaya", "pineapple", "rubber", "sugarcane", "sweetpotato", "taro", "yam", "yam", "common bean", "areca nut",
		"bitter gourd", "calamansi", "citrus", "cowpea", "dragon fruit", "durian", "eggplant", "soursop", "ginger", "chili pepper",
		"okra", "langsat", "mandarin", "mango", "pak choi", "rambutan", "squash", "pomelo", "yam")

	## "Tugi" (codes 20 and 41) is Dioscorea esculenta, the lesser yam
	d <- data.frame(
		hhid = r$hhid,
		plot_id = r$plot_id,
		crop = crops[as.integer(r$crop)],
		field_size = as.numeric(r$area),
		field_distance = as.numeric(r$distance),
		land_tenure = c("sharecropping", "not sharecropping")[as.integer(r$sharecropping)]
	)

	factors <- tolower(r$factors)
	constraint <- paste0(
		ifelse(grepl("drought|dry", factors), "drought;", ""),
		ifelse(grepl("rat", factors), "rats;", ""),
		ifelse(grepl("bird", factors), "birds;", ""),
		ifelse(grepl("pig|animal|cow|carab|cat", factors), "animals;", ""),
		ifelse(grepl("pest|insect|worm|dangaw|snail", factors), "pests;", ""),
		ifelse(grepl("bbtv|tungro|disease", factors), "diseases;", ""),
		ifelse(grepl("landslide", factors), "landslide;", ""),
		ifelse(grepl("lawin|previous typhoon", factors), "earlier typhoon;", ""))

	kg_sack <- as.numeric(r$kg_sack)
	kg_unit <- function(unit) ifelse(tolower(unit) == "kg", 1, ifelse(tolower(unit) == "sacks", kg_sack, NA))

	d17 <- data.frame(d,
		survey_year = 2017L,
		planting_date = "2017",
		harvest = as.numeric(r$harvest17) * kg_unit(r$unit17),
		percentage_sold = as.numeric(r$share_sold) * 100,
		crop_price = as.numeric(r$price) / kg_unit(r$price_unit)
	)
	d17$harvest[d17$harvest == 0] <- NA

	d18 <- data.frame(d,
		survey_year = 2018L,
		planting_date = "2018",
		harvest = ifelse(as.numeric(r$harvest18) == 0, 0, as.numeric(r$harvest18) * kg_unit(r$unit18)),
		yield_loss_storm = as.numeric(r$lost) * 100,
		flood = r$flooded == "1",
		season_constraint = paste0("typhoon;", constraint)
	)
	d18$harvest[!is.na(r$not_harvested)] <- NA
	d18$season_constraint <- sub(";$", "", d18$season_constraint)

	d17$crop_price[d17$crop_price < 1] <- NA

	d <- carobiner::bindr(d17, d18)
	d <- d[!is.na(d$crop), ]

	## 75 ha is not possible with the harvest (59 and 50 sacks); it is probably 0.75
	d$field_size[d$field_size == 75] <- NA
	d$field_size[d$field_size == 0] <- NA
	d$yield <- d$harvest / d$field_size
	d$yield[d$field_size < 0.01] <- NA
	d$yield[d$yield > 0 & d$yield < 50] <- NA
	d$yield[d$crop == "maize" & d$yield > 20000] <- NA
	d$harvest <- NULL
	d$currency <- "PHP"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)

	parts <- c(rice="grain", maize="grain", cocoa="seed", cassava="roots", coffee="none", "garlic;onion"="bulbs", legume="seed",
		rubber="latex", sugarcane="stems", sweetpotato="roots", taro="tubers", yam="tubers", "common bean"="seed", cowpea="seed",
		"areca nut"="seed", ginger="rhizome", "pak choi"="leaves")
	d$yield_part <- parts[d$crop]
	d$yield_part[is.na(d$yield_part)] <- "fruit"

	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d <- merge(d, income, by=c("hhid", "survey_year"), all.x=TRUE)
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
