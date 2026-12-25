# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_revenue: income of the household from sales of the crop in the last year (currency)
# survey_group: planned group of the community in the project (treatment or control)
# variety_preferred: sweetpotato variety that the household prefers

carob_script <- function(path) {

"
Dataset for: GROWING Baseline Survey (2022/2023)

This dataset presents baseline data collected by GROWING, which is being implemented in Northern Ghana by the International Potato Centre (CIP) and CARE International. The baseline data was collected in November 2022 and February 2023. The primary purpose of the dataset is to establish pre-intervention reference conditions for the project's key intervention areas. The project was designed to implement integrated interventions, including agriculture, nutrition, women's empowerment, marketing, financial inclusion, agro-processing, and small livestock rearing. Therefore, the baseline questionnaire was developed with a focus on the project's key performance indicators (KPIs) drawn from this implementation sector. The main purpose of the baseline data collection was to establish pre-intervention conditions for project participants, serve as a benchmark for annual performance monitoring and a point of comparison for longitudinal impact assessment.
"

issues <- "
	Sweetpotato yields are those of the authors: total amount / area, ignoring the reported number of harvests.
	With the number of harvests included, the median sweetpotato yield would be about twice as high.
	Sweetpotato areas were capped by the authors; 229 of 313 are 0.5 acre. The Readme says that areas are likely overestimated.
	Areas of soybean, groundnut and amaranth are farmer estimates; about 6% are larger than all land cultivated by the household.
"

notes <- "
	One record per household and crop, and for sweetpotato one per plot.
	Only soybean, groundnut, amaranth and sweetpotato were surveyed; households without these are not included.
	There are no harvest amounts for soybean, groundnut and amaranth; crop_revenue is given instead.
	Sweetpotato yield is NA for plots below 0.02 ha, and if below 0.1 or above 60 t/ha.
	The survey was before the start of the project; survey_group is the planned treatment of the community.
	planting_date is the year. The months given for a crop are those in which it is normally planted.
	harvest_date is the first month with a major harvest, else with a minor harvest.
	Varieties of soybean, groundnut and amaranth are those of the household.
	seed_source of sweetpotato has all vine sources of the household.
	age, sex and education are of the household head.
	Coordinates are of the district.
	Livestock numbers are converted to TLU (cattle 0.7, donkeys and horses 0.5, pigs 0.2, sheep and goats 0.1, rabbits 0.02, poultry 0.01).
	NOT PROCESSED
	Sweetpotato sales: amounts were changed by the authors, and give prices of 0.7 to 634 GHS/kg.
	Moringa and papaya: there is only revenue, and no data on plots.
	Services, savings, market challenges, climate, assets, nutrition, anthropometry and women's empowerment.
"

	uri <- "doi:10.21223/P3/P9TJCO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = "doi:10.4160/cip.2023.09.003",
		project = "GROWING",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	# the files are in a rar file that is unpacked to a subfolder
	f1 <- ff[basename(ff) == "C01bs_overview_nopii.dta"]
	f2 <- ff[basename(ff) == "C02bs_agriculture_nopii.dta"]
	f3 <- ff[basename(ff) == "C02bs_household_assets_Table_clean_NoPII.dta"]
	f4 <- ff[basename(ff) == "C02bs_m015_1_Crops_Details_Table_nopii.dta"]
	f5 <- ff[basename(ff) == "C02bs_m015_3_Crops_Revenue_Table_nopii.dta"]
	f6 <- ff[basename(ff) == "C02bs_m04_04_SP_Production_Table_nopii.dta"]

	# household
	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	# livestock and other assets
	r3 <- carobiner::read.dta(f3)
	# plots with soybean, groundnut and amaranth
	r4 <- carobiner::read.dta(f4)
	# income from these crops
	r5 <- carobiner::read.dta(f5)
	# sweetpotato plots
	r6 <- carobiner::read.dta(f6)

	acre <- 0.4046863

### household
	d1 <- data.frame(
		hhid = r1$hhid,
		country = "Ghana",
		adm1 = trimws(sub("^[0-9]+-", "", r1$region)),
		adm2 = trimws(sub("^[0-9]+-", "", r1$district)),
		adm3 = trimws(sub(" sub$", "", sub("^[0-9]+-", "", r1$sub_district))),
		location = trimws(sub("^[0-9]+-", "", r1$community_name)),
		survey_group = tolower(r1$treatment_status),
		is_head = TRUE,
		age = as.numeric(r1$age_hoh),
		sex = ifelse(r1$man_head_hh == "Yes", "male", "female"),
		hh_size = as.integer(r1$family_size),
		# a few areas of 7 square meters
		cropland_used = ifelse(r1$land_area < 0.01, NA, r1$land_area)
	)

	level <- c("Never attended school" = "none", "Pre School" = "pre-school", "Middle School" = "junior secondary", "GCSE O Level" = "secondary", "GCSE A Level" = "secondary",
		"Tertiary Education (Polytechnic, training college, university, etc.)" = "tertiary", "Koranic" = "koranic", "Non-formal/School for life" = "non-formal", "Adult education" = "non-formal")
	level[paste0("P", 1:6)] <- "primary"
	level[paste0("JSS", 1:3)] <- "junior secondary"
	level[paste0("SHS", 1:4)] <- "secondary"
	years <- c("Never attended school" = 0, "Pre School" = 0, "P1" = 1, "P2" = 2, "P3" = 3, "P4" = 4, "P5" = 5, "P6" = 6, "JSS1" = 7, "JSS2" = 8, "JSS3" = 9, "SHS1" = 10, "SHS2" = 11, "SHS3" = 12, "SHS4" = 13)
	d2 <- data.frame(
		hhid = r2$hhid,
		education = level[r2$m02_14c],
		education_years = years[r2$m02_14c],
		hh_child_5 = as.integer(r2$m02_21c),
		hh_elders = as.integer(r2$m02_24c),
		interview_date = sprintf("%d-%02d-%02d", as.integer(r2$m02_08c), as.integer(r2$m02_08b), as.integer(r2$m02_08a))
	)
	# 65 elders in one household
	d2$hh_elders[d2$hh_elders > 10] <- NA
	# the survey was between November 2022 and February 2023; other dates are errors
	d2$interview_date[d2$interview_date < "2022-11-01" | d2$interview_date > "2023-02-28"] <- NA

	# -999 is missing
	tlu <- c("Cows" = 0.7, "Drought animal (donkey, horse, bullock)" = 0.5, "Pigs" = 0.2, "Goats" = 0.1, "Sheep" = 0.1, "Rabbits" = 0.02, "Poultry (mature birds only)" = 0.01)
	animals <- r3[r3$this_assets_label %in% names(tlu) & r3$M14_02_r >= 0, ]
	animals$TLU <- animals$M14_02_r * tlu[animals$this_assets_label]
	d3 <- aggregate(TLU ~ hhid, animals, sum)

	geo <- data.frame(
		adm2 = c("Chereponi", "East Mamprusi", "Gushegu", "North Gonja", "Saboba", "West Gonja"),
		longitude = c(0.283, -0.367, -0.217, -1.35, 0.317, -1.817),
		latitude = c(10.138, 10.525, 9.917, 9.533, 9.7, 9.083),
		geo_uncertainty = 25000,
		geo_from_source = FALSE
	)
	d1 <- merge(d1, d2, by = "hhid")
	d1 <- merge(d1, d3, by = "hhid", all.x = TRUE)
	# no livestock was listed
	d1$TLU[is.na(d1$TLU)] <- 0
	d1 <- merge(d1, geo, by = "adm2")

### soybean, groundnut and amaranth
	crops <- c("Soybeans" = "soybean", "Groundnuts" = "groundnut", "Amaranth (rainfed)" = "amaranth", "Amaranth (irrigated)" = "amaranth")
	ha <- c("Acre" = acre, "Hecta" = 1, "Sq meter" = 0.0001, "100 sq m" = 0.01)
	source <- c(crop_seed_source_rSeedsampling = "own farm", crop_seed_source_rPurchasedfor = "village seller", crop_seed_source_rPurchasedfro = "certified supplier", crop_seed_source_rExchanged = "exchanged",
		crop_seed_source_rBorrowedloa = "borrowed", crop_seed_source_rGift = "gift", crop_seed_source_rOrganization = "organization", crop_seed_source_rOtherspecif = "other")
	place <- c(crop_where_grow_rFlatlands = "flat land", crop_where_grow_rAroundriver = "river bank", crop_where_grow_rNearhousebac = "near house")
	# text of the variables that were selected
	pick <- function(x, lab) {
		s <- apply(x[, names(lab)] == 1, 1, function(i) paste(lab[which(i)], collapse = ";"))
		ifelse(s == "", NA, s)
	}
	intercrop <- c("Bambarabeans" = "bambara groundnut", "Beans" = "cowpea", "Guineacorn" = "sorghum", "Maize" = "maize", "Milet" = "pearl millet", "Millet" = "pearl millet",
		"Maize,  Rice, millet, Guinea  corn," = "maize;rice;pearl millet;sorghum", "Maize, beans, Yam, Rice," = "maize;cowpea;yam;rice", "Okro, ayoyo, pepper and  onions" = "okra;jute mallow;chili pepper;onion")

	d4 <- data.frame(
		hhid = r4$hhid,
		label = r4$this_variety_label1,
		crop = unname(crops[r4$this_variety_label1]),
		irrigated = c("Amaranth (rainfed)" = FALSE, "Amaranth (irrigated)" = TRUE)[r4$this_variety_label1],
		field_size = r4$crop_plot_size_r * ha[r4$crop_unit_r],
		landscape_position = pick(r4, place),
		intercropped = r4$crop_how_grow_rIntercroppingm == 1,
		intercrops = intercrop[trimws(r4$crop_other_specify_r)],
		seed_source = pick(r4, source),
		fertilizer_used = r4$crop_fertilizer_rInorganicDAP == 1,
		OM_used = r4$crop_fertilizer_rOrganicmanur == 1,
		inoculated = r4$crop_fertilizer_rBiofertilizer == 1
	)
	# 0 to 4 square meters, and 0 acres, are not credible
	d4$field_size[d4$field_size < 0.001] <- NA
	d4$intercropped[!is.na(d4$intercrops)] <- TRUE
	# the biofertilizer is taken to be rhizobium
	d4$inoculated[d4$crop == "amaranth"] <- NA
	d4$OM_type <- ifelse(d4$OM_used, "unknown", "none")
	# N, P and K are not known if fertilizer was used
	d4$N_fertilizer <- d4$P_fertilizer <- d4$K_fertilizer <- ifelse(d4$fertilizer_used, NA, 0)

	# varieties by household; "Don't know" is dropped
	v <- data.frame(
		hhid = rep(r2$hhid, 3),
		crop = rep(c("soybean", "groundnut", "amaranth"), each = nrow(r2)),
		variety = c(r2$soyaebean_varieties, r2$groundnut_varieties, r2$amaranth_varieties)
	)
	v$variety <- gsub(" ", ";", v$variety)
	v$variety <- gsub("Amaranth_local_variety|Local_variety", "local", v$variety)
	v$variety <- gsub("Amaranth_improved_commercial", "improved", v$variety)
	v$variety <- gsub("Sarinut_2", "Sarinut 2", v$variety)
	v$variety[v$variety %in% c("", "Don't;know")] <- NA
	d4 <- merge(d4, v, by = c("hhid", "crop"), all.x = TRUE)

	label <- c("Soyabeans" = "Soybeans", "Ground nuts" = "Groundnuts", "Amaranth (rainfed)" = "Amaranth (rainfed)", "Amaranth (irrigated)" = "Amaranth (irrigated)")
	d5 <- data.frame(hhid = r5$hhid, label = unname(label[r5$this_revenue_crop_label]), crop_revenue = as.numeric(r5$crop_total_revenue))
	# no price or amount is given
	d5 <- d5[!is.na(d5$label), ]
	d4 <- merge(d4, d5, by = c("hhid", "label"), all.x = TRUE)
	d4$label <- NULL
	d4$currency <- ifelse(is.na(d4$crop_revenue), NA, "GHS")
	d4$planting_date <- "2022"

### sweetpotato
	color <- c(m04_08 = "white", m04_09 = "yellow", m04_10 = "orange", m04_11 = "purple")
	flesh <- apply(r6[, names(color)] == "Yes", 1, function(i) paste(color[which(i)], collapse = ";"))
	h <- as.matrix(r6[, paste0("m04_14", letters[1:12])])
	first <- apply(h, 1, function(i) c(grep("major", i), grep("minor", i), NA)[1])
	# recall period, by household
	i <- match(r6$hhid, r2$hhid)
	start <- r2$m04_02b[i]
	end <- r2$m04_03b[i]
	# April to December is in the first year of a recall period of up to two years
	year <- ifelse(end - start > 1, NA, ifelse(first <= 9, start, end))
	month <- c(4:12, 1:3)[first]

	d6 <- data.frame(
		hhid = r6$hhid,
		field_id = paste(r6$hhid, r6$plot_num, sep = "-"),
		crop = "sweetpotato",
		landscape_position = c("Flatland" = "flat land", "Lowland" = "lowland", "River-banks" = "river bank", "Near house" = "near house")[r6$m04_05],
		field_size = r6$total_area_ha,
		flesh_color = ifelse(flesh == "", NA, flesh),
		intercropped = r6$m04_13 == "Yes",
		yield = r6$tonnes_per_hectare * 1000,
		planting_date = ifelse(is.na(start), NA, as.character(start)),
		harvest_date = ifelse(is.na(year) | is.na(month), NA, sprintf("%d-%02d", as.integer(year), as.integer(month)))
	)
	d6$yield[d6$field_size < 0.02 | d6$yield < 100 | d6$yield > 60000] <- NA

	vines <- c(m03_02a = "own farm", m03_02b = "project", m03_02c = "nearby farmer", m03_02d = "nearby farmer", m03_02e = "distant farmer", m03_02f = "distant farmer", m03_02g = "vine multiplier", m03_02h = "vine multiplier",
		m03_02i = "extension service", m03_02j = "NGO", m03_02k = "market", m03_02l = "seed company", m03_02n = "other")
	vines <- apply(r2[, names(vines)] == "Mentioned", 1, function(i) paste(unique(vines[which(i)]), collapse = ";"))
	pref <- c("APOMUDEN" = "Apomuden", "BOHYE (LIGHT ORANGE)" = "Bohye", "DIEDI (ORIGINAL NAME: TU-PURPLE)" = "Diedi", "JANLOW" = "Janlow", "NAN (DEEP ORANGE)" = "Nan", "SUYOLO" = "Suyolo",
		"LOCAL VARIETY (PURPLE SKIN)" = "local", "LOCAL VARIETY (RED SKIN)" = "local", "LOCAL VARIETY (WHITE SKIN)" = "local", "LOCAL VARIETY (YELLOW SKIN)" = "local")
	d7 <- data.frame(
		hhid = r2$hhid,
		seed_source = ifelse(vines == "", NA, vines),
		variety_preferred = pref[r2$m03_08b],
		season = c("Main growing season" = "major", "Secondary growing season" = "minor", "Dry season" = "dry")[r2$m03_01]
	)
	d6 <- merge(d6, d7, by = "hhid")
	i <- !is.na(d6$yield)
	d6$yield_part <- ifelse(i, "roots", NA)
	d6$yield_isfresh <- ifelse(i, TRUE, NA)

### combine
	d <- carobiner::bindr(d4, d6)
	d <- merge(d1, d, by = "hhid")

	d$survey_year <- 2022L
	d$trial_id <- "GROWING_baseline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
