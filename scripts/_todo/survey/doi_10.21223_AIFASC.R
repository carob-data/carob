# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# survey_group: "participant" (CIP project), "non-participant" (in a project village) or "counterfactual" (other village)

carob_script <- function(path) {

"
Dataset for: Adoption and Effects of Orange-Fleshed Sweetpotato in Malawi

International Potato Center (CIP) and partners collaborated to develop orange-fleshed sweetpotato varieties, such as Chipika, Ana-Kwanire, Kadyaubwerere, Mathuthu, Kaphulira and Zondeni . These varieties were formally released in Malawi between 2009 and 2011 and they were heavily promoted by different development organizations in the country. Its success was attributed to its health related attributes, high yield, high seed quality, and good taste. A representative household survey  to Malawian sweetpotato producers was conducted from May to July 2019. The sample size includes 2492 households located in 166 villages in 27 Districts.  Information was gathered on household and farm characteristics, adoption of sweetpotato varieties, potato production, and market participation, among others.
"

issues <- "
	Basins and maize-equivalent bags of 10, 70 or 100 kg have no sourced weight for sweetpotato; yield is NA (955 of 1777 harvested plots).
	Small harvests are asked per week; it is assumed that they went on in all weeks of the harvest months.
	Areas and harvests are farmer estimates; yields decline strongly with plot size (median 14 t/ha below 0.01 ha, 2 t/ha above 0.2 ha).
	Season 'Winter/Dry 2018' is taken as the crop harvested in the second half of 2018; the years of the dates are derived.
"

notes <- "
	One record per sweetpotato plot in the most recent season (rainfed 2019 or dry season 2018).
	The 259 households that did not grow sweetpotato in these seasons are not included.
	Production is the main harvest plus the small weekly harvests (weekly amount x 4.345 x number of harvest months).
	Local units are converted with the factors for sweetpotato of the Malawi Integrated Household Survey (doi:10.48529/j88n-m216).
	The 10 litre can is the medium pail and the chidebe (tin) the large pail of that survey.
	Yield is only given for plots that were (almost) completely harvested, and per ha of the whole plot, also if intercropped.
	Yield is NA for plots under 20 m2, plots kept for vines, and yields above 60 or below 0.1 t/ha.
	A plot of 150 acres is an error; field_size is NA.
	Varieties are those on the plot; the names of 'other varieties' are from the variety roster if it is clear to which plot they belong.
	seed_source is that of the varieties on the plot when they were first obtained.
	variety_type is OFSP or not, from the names of the released varieties and the flesh color given by the farmer.
	intercrop_fraction is the middle of the reported class.
	age, sex and education are of the household head; the respondent is the head or another member.
	location is the Extension Planning Area. Coordinates are of the main town of the district, or of the EPA if it is in GeoNames.
	Livestock numbers are converted to TLU (cattle 0.7, pigs 0.2, sheep and goats 0.1, rabbits 0.02, poultry 0.01; Jahnke 1982).
	NOT PROCESSED
	Varieties known or grown in earlier years, reasons for not growing them, and variety traits (Adop03, 04, 05).
	Area shares per variety: there is no harvest by variety. Fertilizer and pesticide types and amounts were not asked.
	Training, food consumption, food security, income, assets and housing (Adop01, 07, 08, 09, 12, 13, 15).
"

	uri <- "doi:10.21223/AIFASC"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	fdic <- ff[basename(ff) == "DataDictionary_Adoption OFSP Malawi.xlsx"]
	f1 <- ff[basename(ff) == "Adop01- A, C_Land, CII13-20, C_HHFood, D8-14, E, F21-25, F34-38_VitA, G and I - v1.xlsx"]
	f2 <- ff[basename(ff) == "Adop02- PartA_Household Composition, Roster - v1.xlsx"]
	f3 <- ff[basename(ff) == "Adop03- PartB_Variety Knowledge and Adoption, Roster - v1.xlsx"]
	f6 <- ff[basename(ff) == "Adop06- PartCII_Plot Level Production and Utilization, Roster - v1.xlsx"]
	f10 <- ff[basename(ff) == "Adop10- PartG_Extension Services, Roster - v1.xlsx"]
	f11 <- ff[basename(ff) == "Adop11- PartGII_Group Membership, Roster - v1.xlsx"]
	f14 <- ff[basename(ff) == "Adop14- PartJII_Livestock, Roster - v1.xlsx"]

	# the column names are long, truncated and partly repeated questions
	# the dictionary has one sheet per file, with the short variable names in the order of the columns
	rd <- function(f, sheet) {
		r <- carobiner::read.excel(f, col_types = "text", .name_repair = "minimal")
		names(r) <- carobiner::read.excel(fdic, sheet = sheet, skip = 1)[["Variable name"]]
		r
	}
	# household
	r1 <- rd(f1, "Adop01")
	# household members
	r2 <- rd(f2, "Adop02")
	# varieties known to the household
	r3 <- rd(f3, "Adop03")
	# sweetpotato plots
	r6 <- rd(f6, "Adop06")
	# extension services
	r10 <- rd(f10, "Adop10")
	# group membership
	r11 <- rd(f11, "Adop11")
	# livestock
	r14 <- rd(f14, "Adop14")

### location; GADM adm1 is the district
	# coordinates of the main town of the district, GeoNames
	geo <- data.frame(
		district = c("Balaka", "Blantyre", "Chikwawa", "Chiradzulu", "Chitipa", "Dedza", "Dowa", "Karonga", "Kasungu", "Lilongwe East", "Lilongwe West", "Machinga", "Mangochi", "Mchinji",
			"Mulanje", "Mwanza", "Mzimba South", "Neno", "Nkhatabay", "Nkhotakota", "Nsanje", "Ntcheu", "Ntchisi", "Phalombe", "Rumphi", "Salima", "Thyolo", "Zomba"),
		adm1 = c("Balaka", "Blantyre", "Chikwawa", "Chiradzulu", "Chitipa", "Dedza", "Dowa", "Karonga", "Kasungu", "Lilongwe", "Lilongwe", "Machinga", "Mangochi", "Mchinji",
			"Mulanje", "Mwanza", "Mzimba", "Neno", "Nkhata Bay", "Nkhotakota", "Nsanje", "Ntcheu", "Ntchisi", "Phalombe", "Rumphi", "Salima", "Thyolo", "Zomba"),
		region = c("South", "South", "South", "South", "North", "Central", "Central", "North", "Central", "Central", "Central", "South", "South", "Central",
			"South", "South", "North", "South", "North", "Central", "South", "Central", "Central", "South", "North", "Central", "South", "South"),
		longitude = c(34.9558, 35.0085, 34.8009, 35.1407, 33.2697, 34.3332, 33.9375, 33.9333, 33.4833, 33.7873, 33.7873, 35.3, 35.2645, 32.8802,
			35.5, 34.5248, 33.6, 34.6534, 34.2907, 34.2961, 35.262, 34.6359, 33.9149, 35.6507, 33.8575, 34.4587, 35.1405, 35.3188),
		latitude = c(-14.9793, -15.785, -16.0335, -15.6746, -9.7024, -14.3779, -13.654, -9.9333, -13.0333, -13.9669, -13.9669, -15.1685, -14.4782, -13.7984,
			-16.0316, -15.6026, -11.9, -15.3981, -11.6066, -12.9274, -16.92, -14.8203, -13.5278, -15.8063, -11.0186, -13.7804, -16.0678, -15.386)
	)

### plots
	ha <- c("Acres" = 0.4046863, "Hectares" = 1, "Square metre" = 0.0001, "Square Yards" = 0.0000836127)
	month <- c("January", "Febuary", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December")
	fraction <- c("Less than one-quarter (25%)" = 0.125, "One-Quarter" = 0.25, "Half" = 0.5, "Three-quarter" = 0.75, "More than three-quarter" = 0.875, "Almost all" = 0.95)
	# intercrops; Nseula could not be identified
	incrop <- c("maize" = "maize", "cassava" = "cassava", "pigeonpea" = "pigeon pea", "tomatoes" = "tomato", "beans" = "common bean", "peas" = "pea", "groundnut" = "groundnut",
		"soyabean" = "soybean", "pumkin" = "pumpkin", "vegetables" = "vegetable", "sorghum" = "sorghum", "sunflower" = "sunflower", "sugarcane" = "sugarcane", "cowpea" = "cowpea",
		"cowpeas" = "cowpea", "cow pea" = "cowpea", "nseula" = "unknown", "okra" = "okra", "ocra" = "okra", "pumpkin leaves" = "pumpkin", "amarath leaves" = "amaranth",
		"bambara" = "bambara groundnut", "banana" = "banana", "bananas" = "banana", "blugam" = "eucalyptus", "cucumber" = "cucumber", "irish potato" = "potato", "potato" = "potato",
		"kalongonda" = "velvet bean", "millet" = "millet", "nkhunguzu (local legumes)" = "legume", "rice" = "rice", "sawawa" = "pea", "sesame" = "sesame", "tobbaco" = "tobacco")

	d6 <- data.frame(
		hhid = r6$respid,
		# two households have the same plot number twice
		field_id = make.unique(paste(r6$respid, r6$cii1_plot_no, sep = "-")),
		ssn = r6$cii2a_season,
		season = c("Rainfed 2019" = "wet", "Winter/Dry 2018" = "dry")[r6$cii2a_season],
		district = r6$district,
		location = r6$epa,
		site = carobiner::fix_name(trimws(r1$village), "title")[match(r6$respid, r1$respid)],
		field_size = as.numeric(r6$cii5_area_plot) * ha[r6$cii6_area_unit],
		landscape_position = c("Uplands" = "upland", "Lowlands/ wetlands" = "lowland")[r6$cii3_plot_locat],
		land_tenure = c("Own" = "owned", "Rent" = "rented in", "Borrow for free" = "borrowed", "Borrow for part of the crop (sharecropping)" = "sharecropped in")[r6$cii30_hh_rent_plot],
		farmer_gender = tolower(r6$cii28_who_mgt_plot),
		irrigated = r6$cii7a_plot_irrig == "Yes",
		fertilizer_used = r6$cii7b_fert_used == "Yes",
		pesticide_used = r6$cii7c_pesticid_appl == "Yes",
		weeding_done = r6$cii34_mnth_weed01 != "Did not carry out the activity",
		intercropped = r6$cii8_intercrp == "Yes",
		intercrops = unname(incrop[tolower(ifelse(r6$cii9_main_othr_crp == "Other (specify)", r6$cii9_main_othr_crpo, r6$cii9_main_othr_crp))]),
		intercrop_fraction = fraction[r6$cii10_prop_sp_plot],
		pmonth = match(r6$cii33_mnth_plant01, month),
		hmonth = match(r6$cii36_mnth_main_hvst01, month),
		harvested = r6$cii11_prop_hvst,
		product = r6$cii31_main_sp_prod_plot,
		main = as.numeric(r6$cii37a_mainhvst),
		main_unit = r6$cii37b_mainhvst_unit,
		main_week = as.numeric(r6$cii40b_mainamt_week),
		main_week_unit = r6$cii40c_mainhvst_unit,
		main_months = rowSums(!is.na(r6[, paste0("cii36_mnth_main_hvst0", 1:5)])),
		minor_week = as.numeric(r6$cii44b_minorhvst_amt),
		minor_week_unit = r6$cii44c_minorhvst_unit,
		minor_months = rowSums(!is.na(r6[, paste0("cii35_mnth_pcmeal_hvst0", 1:5)])),
		sold = as.numeric(r6$cii38a_mainamt_inkind),
		sold_unit = r6$cii38b_mainhvst_unit_lbr,
		revenue = as.numeric(r6$cii43_mainhvst_revenue),
		# part of the small harvests was also sold
		small_sold = !(r6$cii41_mainhvst_prop_sold %in% c(NA, "None")) | r6$cii45_minorhvst_sell_root %in% "Yes",
		interview_date = as.character(as.Date(r6$interviewdate, "%d-%m-%Y")),
		survey_group = c("CIP Project Participant" = "participant", "Non Participant" = "non-participant", "Counterfactual" = "counterfactual")[r6$hh_category]
	)
	# 150 acres, for a harvest of one can per week
	d6$field_size[d6$field_size > 50] <- NA
	d6 <- merge(d6, geo, by = "district")

### dates. Rainfed 2019: planted between August 2018 and May 2019. Dry 2018: planted and harvested in 2018, except when planted in Nov-Dec
	wet <- d6$season == "wet"
	pyear <- ifelse(wet, ifelse(d6$pmonth >= 8, 2018, 2019), ifelse(d6$pmonth >= 11 & d6$hmonth %in% 1:7, 2017, 2018))
	hyear <- ifelse(wet, ifelse(d6$hmonth >= 11, 2018, 2019), 2018)
	d6$planting_date <- ifelse(is.na(d6$pmonth), as.character(pyear), sprintf("%d-%02d", pyear, d6$pmonth))
	d6$harvest_date <- ifelse(is.na(d6$hmonth), NA, sprintf("%d-%02d", hyear, d6$hmonth))
	# harvest reported before planting
	d6$harvest_date[which(d6$harvest_date < d6$planting_date)] <- NA

### production (kg)
	# kg of sweetpotato per unit, by region. Source: Malawi Integrated Household Survey,
	# ihs_seasonalcropconversion_factor_2020.csv (World Bank, in dataset doi:10.48529/j88n-m216), crop code 28.
	# There is no factor for the 90 kg bag in the North.
	# Units (in that order): 50 kg bag, 90 kg bag, large pail (chidebe, 20 l tin), medium pail (10 l can), ox-cart
	ihs <- data.frame(
		unit = c("50 Kg  Maize Equiv. Bag", "90 Kg Maize Equiv. Bag", "Chidebe", "10 Ltr Can", "Ox Cart", "Kg", "Tons"),
		North = c(56, NA, 20.6, 9.22, 365.4, 1, 1000),
		Central = c(56, 80.6, 15.2, 7.07, 365.4, 1, 1000),
		South = c(63.4, 87.4, 15, 7.36, 365.4, 1, 1000)
	)
	to_kg <- function(quantity, unit) {
		i <- match(unit, ihs$unit)
		quantity * ifelse(d6$region == "North", ihs$North[i], ifelse(d6$region == "Central", ihs$Central[i], ihs$South[i]))
	}
	kg_main <- to_kg(d6$main, d6$main_unit)
	kg_main_small <- to_kg(d6$main_week, d6$main_week_unit) * 4.345 * d6$main_months
	kg_minor <- to_kg(d6$minor_week, d6$minor_week_unit) * 4.345 * d6$minor_months
	# not harvested in that way
	kg_main[is.na(d6$main)] <- 0
	kg_main_small[is.na(d6$main_week)] <- 0
	kg_minor[is.na(d6$minor_week)] <- 0
	production <- kg_main + kg_main_small + kg_minor
	production[which(production == 0)] <- NA
	# partly harvested, or grown for vines
	production[!(d6$harvested %in% c("All", "Almost all")) | d6$product == "Vines"] <- NA

	d6$yield <- production / d6$field_size
	# yields are 20 to 160 t/ha on plots below 20 m2
	d6$yield[which(d6$field_size < 0.002)] <- NA
	d6$yield[which(d6$yield > 60000 | d6$yield < 100)] <- NA

### sales
	kg_sold <- to_kg(d6$sold, d6$sold_unit)
	kg_sold[which(d6$sold == 0)] <- 0
	# more sold than harvested
	kg_sold[which(kg_sold > 1.01 * kg_main)] <- NA
	# the revenue includes the sales of small harvests, for which there is no amount
	kg_sold[d6$small_sold | is.na(d6$main)] <- NA
	d6$crop_amount_sold <- kg_sold
	d6$crop_price <- d6$revenue / kg_sold
	d6$crop_price[which(kg_sold == 0 | d6$revenue == 0)] <- NA

### varieties on the plot
	vars <- c("Kaphulira", "Zondeni", "Kadyaubwerere", "Chipika", "Anaakwanire", "Mathuthu", "Kenya", "other")
	onplot <- r6[, c("cii12_plotkaphulira", "cii14_plotzondeni", "cii16_plotkadyau", "cii18_plotchipika", "cii20_plotanakwa", "cii22_plotmathuthu", "cii24_plotkenya", "cii26_plotother")] == "Yes"
	dv <- data.frame(
		field_id = make.unique(paste(r6$respid, r6$cii1_plot_no, sep = "-"))[row(onplot)[onplot]],
		variety = vars[col(onplot)[onplot]]
	)
	dv <- merge(dv, d6[, c("field_id", "hhid", "ssn")], by = "field_id")

	d3 <- data.frame(
		hhid = r3$respid,
		# season in which the variety was last grown; varieties of 2019 may also have been grown in 2018
		ssn = ifelse(r3$bi8_last_yr_plant == "2019", "Rainfed 2019", ifelse(r3$bi8a_season == "Winter/Dry 2018", r3$bi8a_season, NA)),
		variety = carobiner::fix_name(trimws(ifelse(grepl("^Other", r3$bi1_sp_var), r3$bi1_sp_varo, r3$bi1_sp_var)), "title"),
		flesh_color = c("Orange" = "orange", "Yellow" = "yellow", "White/Cream" = "white", "Purple" = "purple")[r3$bi2_fleshcolor],
		seed_source = c("Farmer in same village" = "farmer", "Farmer in another village" = "farmer", "Government officer" = "government", "NGO/CIP partner" = "NGO", "CIP project" = "CIP",
			"Bought at market" = "market", "Bought from commercial farmer" = "commercial farmer", "Trained vine multiplier" = "vine multiplier", "Farmer field schools" = "farmer field school",
			"Processors" = "processor", "Other (specify)" = "other")[r3$bi7_src_vine],
		listed = !grepl("^Other", r3$bi1_sp_var)
	)
	d3$variety[!d3$listed & is.na(d3$variety)] <- "Unknown"
	d3$variety[r3$bi1_sp_var == "Other OFSP Variety" & is.na(r3$bi1_sp_varo)] <- "Other OFSP"
	d3$listed <- NULL

	# the named varieties
	dv1 <- merge(dv[dv$variety != "other", ], unique(d3[, c("hhid", "variety", "flesh_color", "seed_source")]), by = c("hhid", "variety"), all.x = TRUE)
	# other varieties: use the names if the household had only one plot, or only one other variety, in that season
	d3o <- d3[!is.na(d3$ssn) & !(d3$variety %in% vars), ]
	d3o <- d3o[!duplicated(d3o[, c("hhid", "ssn", "variety")]), ]
	key <- paste(d3o$hhid, d3o$ssn)
	d3o <- d3o[key %in% names(which(table(key) == 1)) | key %in% names(which(table(paste(d6$hhid, d6$ssn)) == 1)), ]
	names(d3o)[names(d3o) == "variety"] <- "name"
	dv2 <- merge(dv[dv$variety == "other", ], d3o, by = c("hhid", "ssn"), all.x = TRUE)
	dv2$variety <- ifelse(is.na(dv2$name), "unknown", dv2$name)
	dv <- carobiner::bindr(dv1, dv2[, names(dv1)])
	stopifnot(!anyDuplicated(dv[, c("field_id", "variety")]))

	# the six released orange-fleshed varieties; for the others, the color given by the farmer
	dv$ofsp <- ifelse(dv$variety %in% c(vars[1:6], "Other OFSP") | dv$flesh_color %in% "orange", "OFSP", ifelse(is.na(dv$flesh_color), NA, "non-OFSP"))
	dv$ofsp[dv$variety == "Kenya"] <- "non-OFSP"
	dv <- dv[order(dv$field_id, tolower(dv$variety) == "unknown", dv$variety), ]
	dv$variety[dv$variety == "Unknown"] <- "unknown"
	# NA if it is not known for all varieties on the plot
	join <- function(x) if (anyNA(x)) NA else paste(sort(unique(x)), collapse = ";")
	dvp <- aggregate(cbind(variety, flesh_color, ofsp, seed_source) ~ field_id, data = dv, FUN = join, na.action = na.pass)
	names(dvp)[names(dvp) == "ofsp"] <- "variety_type"
	d <- merge(d6, dvp, by = "field_id", all.x = TRUE)

### household
	d1 <- data.frame(
		hhid = r1$respid,
		farmland_owned = as.numeric(r1$ci1a_landowned) * ha[r1$ci1b_unit_landowned],
		# minutes walking
		market_timeto = as.numeric(r1$q16_mkt),
		market_type = c("Homesteads" = "home", "At the field" = "farm gate", "Local market" = "local market", "Distant market" = "distant market", "Roadside" = "roadside",
			"Deliver directly  to other  client(s)" = "delivered to clients")[r1$cii52_sp_point_sale],
		# asked if the household sought credit
		credit_access = r1$gi4_get_credit == "Yes"
	)
	# the unit is not reported for 14 households without land
	d1$farmland_owned[which(as.numeric(r1$ci1a_landowned) == 0)] <- 0

	d2 <- data.frame(
		hhid = r2$respid,
		hh_size = as.integer(r2$a1_hh_size),
		sex = tolower(r2$a23_sex_hhm),
		age = as.numeric(r2$a25_age_of_hhm),
		education = c("None" = "none", "Primary" = "primary", "Secondary Junior" = "junior secondary", "Secondary Senior" = "senior secondary", "Tertiary" = "tertiary",
			"Adult Education" = "adult education")[r2$a27_educ_lvl_hhm],
		education_years = as.numeric(r2$a27_educ_years),
		occupation = tolower(sub(" \\(specify\\)", "", r2$a29_hhm_main_occup)),
		civil_status = tolower(r2$a26_marital_hhm)
	)[r2$a24_rship_hhh == "Household head", ]

	# one head has 61 years
	d2$education_years[which(d2$education_years > 30)] <- NA

	d10 <- data.frame(
		hhid = r10$respid,
		# days of contact with an extension officer or lead farmer in the season; asked by service, and the same visit can be for more than one service
		extension_visits = ifelse(r10$gi1_ext_contact == "No", 0, as.numeric(r10$gi22_no_ext_contactday))
	)
	d10 <- aggregate(extension_visits ~ hhid, data = d10, FUN = max)

	d11 <- data.frame(hhid = r11$respid, cooperative_member = r11$gii1_hh_inv_group == "Yes")
	d11 <- aggregate(cooperative_member ~ hhid, data = d11, FUN = any)

	tlu <- c("Cows" = 0.7, "Bulls" = 0.7, "Heifers- young" = 0.7, "Calves" = 0.7, "Pigs" = 0.2, "Goats" = 0.1, "Sheep" = 0.1, "Rabbits" = 0.02,
		"Chickens" = 0.01, "Ducks" = 0.01, "Pigeons" = 0.01, "Turkeys" = 0.01, "Guinea Fowls" = 0.01)
	d14 <- data.frame(hhid = r14$respid, TLU = as.numeric(r14$jii2_no_lvstk) * tlu[r14$jii1_lvstk])
	d14 <- aggregate(TLU ~ hhid, data = d14, FUN = sum)

	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d10, by = "hhid", all.x = TRUE)
	d <- merge(d, d11, by = "hhid", all.x = TRUE)
	d <- merge(d, d14, by = "hhid", all.x = TRUE)
	# only households with livestock are in the livestock roster
	d$TLU[is.na(d$TLU)] <- 0

	# towns that are the center of the EPA (GeoNames)
	i <- d$location == "Mponela"
	d$longitude[i] <- 33.7401
	d$latitude[i] <- -13.5319
	i <- d$location == "Chipoka"
	d$longitude[i] <- 34.5157
	d$latitude[i] <- -13.9933
	d$geo_uncertainty <- ifelse(d$location %in% c("Mponela", "Chipoka"), 15000, 40000)
	d$geo_source <- "GeoNames"
	d$geo_from_source <- FALSE
	d$country <- "Malawi"

	d$crop <- "sweetpotato"
	d$yield_part <- "roots"
	d$yield_isfresh <- TRUE
	d$currency <- "MWK"
	d$survey_year <- 2019L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# location (EPA) by season
	d$trial_id <- paste(d$location, d$season, sep = "_")

	d[c("ssn", "district", "region", "pmonth", "hmonth", "harvested", "product", "main", "main_unit", "main_week", "main_week_unit", "main_months",
		"minor_week", "minor_week_unit", "minor_months", "sold", "sold_unit", "revenue", "small_sold")] <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
