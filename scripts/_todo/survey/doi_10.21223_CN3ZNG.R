# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop (ha)
# crop_sold: did the household sell (some of) the crop?
# crop_revenue: income of the household from sales of the crop in the last year (currency)
# survey_group: "intervention" or "control"

## NEW VALUES
# land_prep_method: "flat" (planted in flat beds or without raising the soil)

carob_script <- function(path) {

"
Dataset for: The Viable Sweetpotato Technologies in Africa (VISTA)-Mozambique: Endline survey for Nampula and Zambezia Provinces

The endline survey for Viable Sweetpotato Technologies in Africa (VISTA) project in Mozambique was conducted in November-December, 2018 in 15 districts: 11 in  Nampula province (11 districts in Nampula Province (Nampula City, Rapale, Murrupula, Malema, Mecuburi, Meconta, Monapo, Mogovolas, Moma, Larde and Angoche) and 4 in Zambezia Province (Alto Molocue, Gurue, Mocuba and Gile). The survey covered 1, 538 households from these 15 districts. A multi-stage sampling procedure was used in selecting households for the study. The first stage involved stratifying the 15 districts into two strata: the pilot districts that were first to be exposed to the intervention from 2014 and the expansion districts that were exposed from 2016. The second stage involved the random selection of the intervention and control villages from the list that was identified by the project staff and local agriculture and health extension officers at the beginning of the project. Once the villages were selected, the households from these villages who were among the 2,955 households interviewed during a baseline survey in 2015 and follow-up survey in 2017 were listed to create as the sampling frame from which the 1,538 households for the 2018/19 survey were randomly selected. This way, the households interviewed in previous surveys were revisited in the 2018/19 survey providing the opportunity to understand farmer experiences with OFSP and adoption, retention and dis-adoption patterns.  The number of villages per district and households per village was proportional to size. A structured household survey was used for data collection. The questionnaire had several modules including household socio-demographic characteristics; crop production and sales; knowledge, attitudes and practices on sweetpotato; preferred attributes for sweetpotato varieties; growing of OFSP in previous and current seasons; nutrition and vitamin A knowledge; intake of vitamin A rich foods including OFSP, dietary diversity and food security status.
"

issues <- "
	The 'beans' are recorded as common bean, but could be cowpea in Nampula.
	The crop variables are labeled 2016/17 in the data and 2017/18 in the dictionary. 2017/18 is used, because these answers agree with the orange-fleshed sweetpotato (OFSP) grown in 2017/18.
	The number of upland and lowland fields is as reported, with a few very high values.
"

notes <- "
	There are no harvest amounts, so there is no yield. One record for each crop of the household, and one for each sweetpotato plot.
	Households can not be linked to the 2015 baseline (doi:10.21223/P3/NN00OC): hhid is not from the same list (districts do not agree) and the column for the 2015 number is empty.
	hhid is the household number m02_06; the variable called hhid in the data has duplicates.
	The areas of sweetpotato plots are said to be in ha, but are also in m2. Values above 10 are taken to be m2; this agrees with the area of OFSP in m2 that was also asked. Areas larger than the cropland of the household are NA.
	Bags of sweetpotato sold ('equivalent maize bag') are converted with the weights in doi:10.21223/P3/P9TJCO; for example 36 kg for a 50 kg maize bag. Cans have no sourced weight.
	Planting method and vine source were asked for sweetpotato as a whole and are repeated for the plots.
	Coordinates are for the districts.
	NOT PROCESSED: OFSP area recalled for 2014/15 to 2016/17; codes for administrative post and locality without labels; vine conservation and exchange; participation in project activities; preferred varieties.
	NOT PROCESSED: children and health, nutrition, vitamin A knowledge, food security, housing.
"

	uri <- "doi:10.21223/CN3ZNG"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = "VISTA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "VISTA_2018_survey_dataset_cleaned.dta"]
	r <- haven::read_dta(f, encoding="latin1")
	district <- as.character(haven::as_factor(r$ad2))
	r <- haven::zap_labels(r)

### households
	d1 <- data.frame(
		hhid = as.character(r$m02_06),
		country = "Mozambique",
		adm2 = carobiner::fix_name(district, "title"),
		location = carobiner::fix_name(trimws(r$ad5_a), "title"),
		survey_group = c("control", "intervention")[r$m02_10 + 1],
		# one date has 2028
		interview_date = as.character(as.Date(sub("2028", "2018", r$m02_08a), "%d/%m/%Y")),
		age = r$m02_14a,
		education = c("none or pre-school", paste("standard", 1:12))[ifelse(r$m02_14c > 12, NA, r$m02_14c) + 1],
		education_years = ifelse(r$m02_14c > 12, NA, r$m02_14c),
		hh_size = r$m02_25,
		hh_child_5 = r$m02_21c,
		hh_elders = r$m02_24c,
		cropland_used = r$m02_30,
		n_fields = as.integer(r$g01a + r$g01b),
		credit_access = r$m02_33 == 1,
		hired_labour = r$g0a > 0
	)
	d1$hh_size[d1$hh_size == 0] <- NA
	d1$cropland_used[d1$cropland_used == 0] <- NA
	d1$n_fields[d1$n_fields == 0] <- NA
	d1$adm1 <- ifelse(d1$adm2 %in% c("Alto Molocue", "Gile", "Gurue", "Mocuba"), "Zambezia", "Nampula")

	# coordinates for shared districts are as in doi:10.21223/P3/NN00OC
	geo <- data.frame(
		adm2 = c("Alto Molocue", "Angoche", "Gile", "Gurue", "Larde", "Malema", "Meconta", "Mecuburi", "Mocuba", "Mogovolas", "Moma", "Monapo", "Murrupula", "Nampula City", "Rapale"),
		latitude = c(-15.6458, -16.233, -16.143, -15.4636, -16.450, -14.950, -14.9833, -14.650, -16.833, -15.700, -16.767, -14.9167, -15.4500, -15.117, -15.0500),
		longitude = c(37.6639, 39.909, 38.374, 36.9817, 39.500, 37.417, 39.8500, 38.900, 36.983, 39.267, 39.217, 40.3000, 38.6667, 39.267, 39.2000),
		geo_uncertainty = 30000,
		geo_from_source = FALSE
	)
	d1 <- merge(d1, geo, by="adm2", all.x=TRUE)

### crops other than sweetpotato: grown, sold, and money earned (MZN)
	crops <- data.frame(
		crop = c("maize", "rice", "sorghum", "cassava", "common bean", "groundnut", "banana", "sugarcane", "papaya", "mango", "guava"),
		grown = c("g05_01", "g05_02", "g05_03", "g05_04", "g05_09", "g05_10", "g05_11", "g05_12", "g24k", "g24j", "g24l"),
		sold = c("g06_01", "g06_02", "g06_03", "g06_04", "g06_09", "g06_10", "g06_11", "g06_12", "g25k", "g25j", "g25l"),
		earned = c("g07a", "g07b", "g07c", "gi07d", "g07f", "g07g", "g07h", "g07i", NA, NA, NA)
	)
	d2 <- lapply(1:nrow(crops), function(i) {
		x <- data.frame(
			hhid = as.character(r$m02_06),
			crop = crops$crop[i],
			# missing if the household did not sell any crop
			crop_sold = r[[crops$sold[i]]] %in% 1,
			crop_revenue = if (is.na(crops$earned[i])) NA else r[[crops$earned[i]]]
		)
		x[r[[crops$grown[i]]] == 1, ]
	})
	d2 <- do.call(rbind, d2)

### sweetpotato plots
	# kg of sweetpotato: kg, and maize bags of 100, 90, 70, 50, 25 and 10 kg
	kg <- c("1"=1, "3"=72.45, "4"=65.1, "5"=50.92, "7"=36.225, "8"=18.113, "9"=7.2)
	d3 <- lapply(1:5, function(i) {
		x <- r[paste0(c("m04_05_", "m04_06_", "m04_13_", "m04_19a_", "m04_19b_", "m04_19c_"), i)]
		names(x) <- c("place", "area", "intercropped", "sold", "unit", "value")
		flesh <- r[paste0(c("m04_08_", "m04_09_", "m04_10_", "m04_11_"), i)] == 1
		data.frame(
			hhid = as.character(r$m02_06),
			crop = "sweetpotato",
			field_id = as.character(i),
			landscape_position = c(NA, "upland", "lowland")[x$place],
			crop_area = ifelse(x$area > 10, x$area / 10000, x$area),
			intercropped = x$intercropped == 1,
			flesh_color = apply(flesh, 1, \(y) paste(c("white", "yellow", "orange", "purple")[which(y)], collapse=";")),
			crop_sold = x$sold > 0,
			crop_amount_sold = x$sold * kg[as.character(x$unit)],
			crop_revenue = x$value
		)[!is.na(x$place) | !is.na(x$area), ]
	})
	d3 <- do.call(rbind, d3)
	d3$crop_amount_sold[which(d3$crop_amount_sold == 0 | d3$crop_amount_sold > 20000)] <- NA
	d3$crop_price <- d3$crop_revenue / d3$crop_amount_sold
	# errors in the amount, unit or value
	d3$crop_price[which(d3$crop_price < 1 | d3$crop_price > 50)] <- NA

	# households that grew sweetpotato but have no plot data
	i <- which(r$g05_05 == 1 & !(r$m02_06 %in% d3$hhid))
	d4 <- data.frame(
		hhid = as.character(r$m02_06[i]),
		crop = "sweetpotato",
		flesh_color = apply(r[i, c("g05_06", "g05_07", "g05_08")] == 1, 1, \(y) paste(c("white", "yellow", "orange")[which(y)], collapse=";")),
		crop_sold = r$g06_05[i] %in% 1,
		crop_revenue = r$g07e[i]
	)
	d3 <- carobiner::bindr(d3, d4)
	d3$flesh_color[d3$flesh_color == ""] <- NA

	# most important source of vines
	sources <- c("own farm", "project", "nearby farmer", "nearby farmer", "distant farmer", "distant farmer", "vine multiplier", "vine multiplier", "extension service", "NGO", "market", "seed company", "research institution", "other")
	d5 <- data.frame(
		hhid = as.character(r$m02_06),
		seed_source = apply(r[sprintf("m03_03p_%02d", 1:14)] == 1, 1, \(y) paste(unique(sources[which(y)]), collapse=";")),
		# raised beds, flat beds, ridges, mounds, not raised
		land_prep_method = apply(r[paste0("n36_", 1:5)] == 1, 1, \(y) paste(c("raised beds", "flat beds", "ridge tillage", "hilling", "flat")[which(y)], collapse=";"))
	)
	d5$seed_source[d5$seed_source == ""] <- NA
	# "flat beds" is not raised either
	d5$land_prep_method <- gsub("flat beds;flat|flat beds", "flat", d5$land_prep_method)
	d5$land_prep_method[d5$land_prep_method == ""] <- NA
	d3 <- merge(d3, d5, by="hhid")

	d <- carobiner::bindr(d2, d3)
	d$crop_revenue[which(d$crop_revenue == 0)] <- NA
	d$currency <- ifelse(is.na(d$crop_revenue), NA, "MZN")
	d <- merge(d1, d, by="hhid")
	d$crop_area[which(d$crop_area == 0 | d$crop_area > 1.1 * d$cropland_used)] <- NA

	d$planting_date <- "2017"
	d$harvest_date <- "2018"
	d$survey_year <- 2018L
	# the households are the unit of the survey; there are no trials
	d$trial_id <- "VISTA_endline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
