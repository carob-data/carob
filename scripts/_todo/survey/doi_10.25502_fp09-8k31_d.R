# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sustainable_practices: sustainable practices that the farmer has used for maize and has not discontinued
# food_shortage_months: months in which the household barely has enough food (lean period)
# credit_used: did the household obtain credit in the survey season?

carob_script <- function(path) {

"Baseline Study for SWEF Project in Mozambique

The Sofala Province Water, Energy, and Food Security (SWEF) project and Climate Smart Agriculture and Water Project (CSAW) project are two 4-year – 1 August 2020 to 31 July 2024 – initiatives implemented by the International Institute of Tropical Agriculture (IITA) and the National Cooperative Business Association (NCBA), Cooperative League of the United States of America (CLUSA) in the Sofala province of Mozambique. Funded by the Austrian Development Agency (ADA), the initiatives aim to improve adaptive capacities to climate change, crop and livestock productivity and access to market, clean energy alternatives, safe water and sanitation facilities, and to reduce poverty among smallholder farmers in three districts of Sofala, namely, Búzi, Caia and Machanga.
"

issues <- "
	The data are from northern Ghana, not from Mozambique as the title, Region, District and GPS say. To be confirmed with IITA.
	The unit of the fertilizer amounts is not given; up to 15 was used as bags of 50 kg, 25 and more as kg.
	The unit of the maize area is not given; it was used as acres, like the areas of the plots and other crops.
	'Beans' was used as cowpea, because common bean is not usual in northern Ghana. Please check.
	Groundnut yields are missing: a bag is 82 kg shelled or 37 kg in the shell, and the source does not say which.
"

notes <- "
	Reasons to use Ghana: the GPS of the tablets (column GIS) is in northern Ghana for all 100 interviews.
	The answers refer to Ghanaian peoples (Sissala, Waala, Talensi), 'other region in Ghana' and Ghanaian companies.
	The questionnaire uses Ghana cedi and Ghanaian maize varieties. The interviews (May 2019) are from before the project (2020).
	Column GPS (Mozambique) is one row longer than the interviews, and does not match the districts (Caia is 200 km further north).
	The coordinates are those of the tablet when the form was started; rounded to 0.01 degree. It is often not the farm.
	adm1 was derived from these coordinates.
	Interviews 66, 71, 94 and 96 are copies of 65, 70, 93 and 95 (also the same start and end time), and were removed.
	Yield is the harvest divided by the area of the crop, not by the size of the plot, which can be larger.
	Bag weights (kg) are from the Ghana Agricultural Integrated Pilot Survey 2018: maize 100, millet 93, paddy rice 84,
	and sorghum, cowpea and soybean 109. https://microdata.worldbank.org/index.php/catalog/5754/variable/V587
	Household 60 has one maize plot, called Plot-1 in one table and Plot-2 in the other; they were combined.
	Not used because implausible: 6 kg of soybean on 2 acres (28), 25 kg of millet on 1 acre (36), 0 t of cashew (78).
	Fertilizer amounts not used: they do not fit the cost (51, 52 and 65), or are above 1000 kg/ha (72, 78, 93 and 98).
	Wang data is the maize variety Wang Dataa. Agric is a general name for improved varieties.
	Mamaba is a hybrid according to the questionnaire.
	N, P and K are not known for NPK because the grade is not given.
	Each crop has its own area; the source does not say if crops on the same plot were mixed.
	NOT PROCESSED
	responses.csv: columns Region, District and GPS, because they are not correct
	responses.csv: migration, insurance (contradictory answers), rainfall perception, religion, status
	section-a: years of ownership and use, deed, distance to the plot
	section-b: years, area and reasons of adoption
	section-c: amount of seed (many in bowls, and the amounts in kg vary from 1 to 50 kg per acre)
	section-d: harvests in mini bags and bowls (no weight), amounts consumed, sold, stored and given away
	section-e: harvests of groundnut, and harvests in mini bags and bowls; amounts sold (unit not clear), agrochemicals
	section-f: household expenditures; section-g: social networks
"

	uri <- "doi:10.25502/fp09-8k31/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "SWEF",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 60
	)

	f1 <- ff[basename(ff) == "responses.csv"]
	f2 <- ff[basename(ff) == "section-a.-land.csv"]
	f3 <- ff[basename(ff) == "section-b.-adoption.csv"]
	f4 <- ff[basename(ff) == "section-c.-crop-budget.csv"]
	f5 <- ff[basename(ff) == "section-d.-harvest-.csv"]
	f6 <- ff[basename(ff) == "section-e.-other-crop.csv"]

	# households
	r1 <- read.csv(f1, na.strings=c("", "NA"))
	# plots
	r2 <- read.csv(f2, na.strings=c("", "NA"), strip.white=TRUE)
	# sustainable practices
	r3 <- read.csv(f3, na.strings=c("", "NA"), strip.white=TRUE)
	# inputs for maize, one plot for each household
	r4 <- read.csv(f4, na.strings=c("", "NA"), strip.white=TRUE)
	# maize harvest, one plot for each household
	r5 <- read.csv(f5, na.strings=c("", "NA"), strip.white=TRUE)
	# other crops
	r6 <- read.csv(f6, na.strings=c("", "NA"), strip.white=TRUE)

	acre <- 0.4046863

	# the last row only has a GPS position
	r1 <- r1[!is.na(r1$Response), ]
	gis <- do.call(rbind, strsplit(r1$GIS, ","))
	d1 <- data.frame(
		hhid = as.character(r1$Response),
		country = "Ghana",
		longitude = round(as.numeric(gis[,2]), 2),
		latitude = round(as.numeric(gis[,1]), 2),
		geo_from_source = TRUE,
		geo_uncertainty = 10000,
		geo_source = "GPS of the tablet at the start of the interview",
		interview_date = substr(r1$Start_Time, 1, 10),
		survey_year = 2019L,
		sex = c("male", "female")[r1$Sex],
		is_head = r1$Relship_HH == 1,
		hh_size = r1$Hhold_size,
		education_years = r1$Yrs_educ,
		occupation = ifelse(grepl("^Farmer", r1$Main_occu), "farming", tolower(r1$Main_occu)),
		# one value is a calendar year (1996)
		farming_experience = ifelse(r1$Exp_farm > 80, NA, r1$Exp_farm),
		cooperative_member = r1$mem_org == "Yes",
		credit_used = r1$sour_crdt == "Yes",
		extension_visits = ifelse(r1$ext_visit == "No", 0, carobiner::replace_values(trimws(r1$F_o_v),
			c("weekly", "monthly", "once in 3 months", "once every 6 months", "Once a year a year"), c(52, 12, 4, 2, 1)))
	)
	d1$extension_visits <- as.numeric(d1$extension_visits)
	d1$adm1 <- ifelse(d1$latitude < 10, "Northern", ifelse(d1$longitude < -1.5, "Upper West", "Upper East"))

	dst <- as.numeric(gsub("km", "", r1$Val_dist))
	d1$market_distance <- ifelse(r1$Unit_dist == "KM", dst, ifelse(r1$Unit_dist == "Miles", dst * 1.609, NA))
	# minutes
	d1$market_timeto <- ifelse(r1$Unit_dist == "Walking distance", dst, NA)

	d1$food_shortage_months <- sapply(strsplit(tolower(r1$lean_perd), ", "), \(x) {
		x <- substr(trimws(x), 1, 3)
		paste(x[order(match(x, tolower(month.abb)))], collapse=";")
	})

	# size of the farm; not for the household with a plot measured in poles
	d2 <- aggregate(list(farmland = ifelse(r2$LndSiz_unt == "Acre", r2$LndSiz_val * acre, NA)), list(hhid = r2$Response), sum)

	d2b <- data.frame(
		hhid = r2$Response,
		field_id = r2$Plt_farm,
		land_tenure = carobiner::replace_values(r2$Lndtenu,
			c("Owned by respondent", "Owned by family", "Owned by other household member", "Community land, distributed by the chief"),
			c("owned", "family", "family", "communal"))
	)
	# household 57 has two plots with the same name (and the same tenure)
	d2b <- unique(d2b)
	stopifnot(!anyDuplicated(d2b[, c("hhid", "field_id")]))

	i <- r3$SAS_maiprdt == "Yes" & r3$disc_SAS %in% "No"
	d3 <- aggregate(list(sustainable_practices = tolower(r3$SASs_type[i])), list(hhid = r3$Response[i]), \(x) paste(sort(unique(x)), collapse=";"))

	# maize: one record for each household in both tables
	stopifnot(!anyDuplicated(r4$Response), !anyDuplicated(r5$Response), setequal(r4$Response, r5$Response))

	h <- r5$Qty_Valu
	h[grepl("^4  Flood", h)] <- "4"
	h[grepl("^6 Yes", h)] <- "6"
	# household 85; the text says that the size of the plot is not correct
	h[grepl("^3.5 maxi bag", h)] <- NA
	h <- as.numeric(gsub(" bags", "", h))
	d5 <- data.frame(
		hhid = r5$Response,
		harvest = ifelse(r5$Qty_harUnt %in% c("Maxi bag", "100Kg"), h * 100, NA)
	)

	# bags of 50 kg, or kg. The cost is mostly 60 to 100 cedi for 50 kg, with either unit
	kg1 <- ifelse(r4$Qtyfert_1st <= 15, r4$Qtyfert_1st * 50, r4$Qtyfert_1st)
	kg2 <- ifelse(r4$Qtyfert_.2nd <= 15, r4$Qtyfert_.2nd * 50, r4$Qtyfert_.2nd)
	products <- c("NPK", "Urea", "Ammonium sulfate")
	# DAS is the terminag term for ammonium sulfate
	terms <- c("NPK", "urea", "DAS")
	t1 <- terms[match(r4$Tofert_1st, products)]
	t2 <- terms[match(r4$Tofert_2nd, products)]
	t1[kg1 %in% 0] <- NA
	t2[kg2 %in% 0] <- NA
	ftype <- ifelse(is.na(t1), "none", ifelse(is.na(t2) | t1 == t2, t1, paste0(t1, ";", t2)))
	kg2[is.na(t2)] <- 0
	area <- r4$area_maize * acre
	rate <- ifelse(ftype == "none", 0, (kg1 + kg2) / area)
	rate[(r4$Response %in% c(51, 52, 65)) | (rate > 1000)] <- NA

	v <- gsub(",? *(Do not know)?$", "", r4$Variety)
	improved <- grepl("Wang|Agric|Obatanpa", v)

	d4 <- data.frame(
		hhid = r4$Response,
		field_id = r4$mainplot,
		crop = "maize",
		field_size = area,
		variety = ifelse(grepl("Wang", v), "Wang Dataa", ifelse(grepl("Obatanpa", v), "Obatanpa",
			ifelse(grepl("Mamaba", v), "Mamaba", ifelse(tolower(r4$Other) %in% "goyata", "Goyata", NA)))),
		variety_type = ifelse(grepl("hybrid", v), "hybrid", ifelse(improved, "improved", ifelse(grepl("^Local", v), "local", NA))),
		seed_source = tolower(r4$obtai_seed),
		seed_cost = r4$Total_Cost / area,
		planting_method = ifelse(r4$How_sowcrp == "Dibbling in a line", "dibbling;line sowing", "dibbling"),
		fertilizer_used = ftype != "none",
		fertilizer_type = ftype,
		fertilizer_amount = rate,
		N_fertilizer = rate * c(0, 0.46, 0.21)[match(ftype, c("none", "urea", "DAS"))],
		P_fertilizer = rate * c(0, 0, 0)[match(ftype, c("none", "urea", "DAS"))],
		K_fertilizer = rate * c(0, 0, 0)[match(ftype, c("none", "urea", "DAS"))],
		# values of 4 and 10 (households 2, 4 and 68) are an amount, not a cost
		fertilizer_cost = ifelse(ftype == "none", 0, ifelse(r4$Totalcost <= 10, NA, r4$Totalcost)) / area,
		herbicide_used = r4$herbicide == "Yes",
		herbicide_cost = ifelse(r4$herbicide == "No", 0, r4$Tcost_herb) / area,
		insecticide_used = r4$insecticide == "Yes"
	)
	d4 <- merge(d4, d5, by="hhid", all.x=TRUE)
	d4 <- merge(d4, d3, by="hhid", all.x=TRUE)

	crop <- carobiner::replace_values(tolower(r6$Crop_type),
		c("millet", "soybeans", "beans", "bambara beans"),
		c("pearl millet", "soybean", "cowpea", "bambara groundnut"))
	bag <- c("pearl millet"=93, rice=84, sorghum=109, cowpea=109, soybean=109)[crop]
	price <- ifelse(r6$Pric_unit > 0, r6$Pric_unit, NA)
	d6 <- data.frame(
		hhid = r6$Response,
		field_id = r6$Plt_farmn,
		crop = crop,
		field_size = r6$Area_Value * acre,
		seed_cost = r6$cost_pltmat / (r6$Area_Value * acre),
		harvest = ifelse(r6$Yield_Unit == "Maxi bag", r6$Value_Yield * bag, ifelse(r6$Yield_Unit == "Kg", r6$Value_Yield, NA)),
		# prices below 50 cedi can't be for a maxi bag
		crop_price = ifelse(r6$Yield_Unit == "Maxi bag" & price >= 50, price / bag, ifelse(crop == "cotton", price, NA))
	)
	# implausible; see notes
	d6$harvest[r6$Yield_Unit == "Kg" & d6$crop != "cotton"] <- NA

	d <- carobiner::bindr(d4, d6)
	d$yield <- d$harvest / d$field_size
	d$harvest <- NULL
	d$yield_part <- ifelse(d$crop %in% c("maize", "pearl millet", "rice", "sorghum"), "grain", ifelse(d$crop == "cotton", "bolls", "seed"))
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$currency <- "GHS"
	# season of 2018, according to the questionnaire
	d$planting_date <- "2018"

	n <- nrow(d)
	d <- merge(d, d2b, by=c("hhid", "field_id"), all.x=TRUE)
	d <- merge(d, d2, by="hhid", all.x=TRUE)
	d <- merge(d1, d, by="hhid")
	stopifnot(nrow(d) == n)

	# copies of other interviews
	d <- d[!(d$hhid %in% c("66", "71", "94", "96")), ]

	# the household is the unit of the survey
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
