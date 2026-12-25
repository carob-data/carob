# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area of the plot that was used for this crop (ha); field_size is the size of the plot (as in doi_10.7910_DVN_U9FG2N)
# slope_class: slope of the plot as a class (checked: land_slope is in degrees) (as in doi_10.7910_DVN_CBYBOU)
# soil_conservation: soil conservation practices used on the plot (as in doi_10.7910_DVN_H6RWOO)
# crop_manager: household member(s) that manage the plot (as in doi_10.25502_6W1Q-XJ07_D)
# residue_left_perc: percentage of the residue of this crop that is left on the field (checked: previous_crop_residue_perc is for the previous crop)
# residue_use: what the residue of the crop that is not left on the field is used for (as in doi_10.25502_6W1Q-XJ07_D)
# farming_years: number of years that the farmer has been farming (checked: age)
# farmer_group: is the household a member of a farmer or community group? (checked: cooperative_member is for agricultural cooperatives)
# extension_access: did the household receive agricultural extension services in the past year?
# labour_source: source of farm labour (as in doi_10.25502_wcbr-ck09_d)
# offfarm_worker: does a household member work on land of other people? (as in doi_10.25502_14m8-cs44_d)
# wealth_class: wealth category of the household (as in doi_10.25502_6W1Q-XJ07_D)
# heads_sold: number of animals sold in the past year (long table)
# animal_price: price of an animal when sold (currency per head) (long table)

carob_script <- function(path) {

"
An integrated approach for understanding the factors that facilitate or constrain the adoption of soil carbon enhancing practices in East Africa, specifically Western Kenya

The survey data on soil carbon enhancing practices in western Kenya is systematically organized in Microsoft Excel tables. The data entails general household characteristics, plot characteristics, practices implemented, yield, inputs, livestock ownership, social capital, access to credit, access to extension services and sources of income.

The survey was carried out in Western Kenya in Kakamega and Vihiga counties. The counties are characterized as high agricultural area but are of low agricultural productivity as a result of poor farming techniques, low soil fertility, soil erosion and degradation. The snowballing technique was used to generate a sample of 334 farmers.
"

issues <- "
	Total harvest of 0 in one of the seasons: it is not clear if the crop failed or was not grown. yield is NA for these (270 records).
	65% of the fertilized plots got two or more products, but only their total amount is reported: N_fertilizer and P_fertilizer are NA.
	NPK grade is not reported: N_fertilizer and P_fertilizer are NA.
	Fertilizer price is 1 to 13 KES/kg for 14 plots (median is 68). The unit price may have been entered as total cost. Kept as reported.
	Leafy vegetables: harvest is labelled as kg, but could be bunches, as for kale.
	Crop code 19 has no label (crop is 'unknown').
	Several sub-locations could not be located; these have the coordinates of the county capital.
"

notes <- "
	One record for each household, plot, crop and season. The seasons are the long and short rains of 2017.
	Data paper: Kanyenji et al. 2020, doi:10.1038/s41597-020-0374-1.
	QTACSN is the Ethiopia survey of the same project; it has other households.
	yield: from YieldS1 and YieldS2 (kg/acre). These are the harvest divided by the area used for the crop.
	crop_area: harvest / yield, not directly reported.
	intercropped: inferred; TRUE if the areas of the crops add up to more than the plot size.
	yield is NA for banana and kale. The numbers are bunches (sales are in bunches; median harvest of banana is 20).
	yield set to NA (kg/ha): maize 44479, 22239 (180, 90 kg on 0.01 acre), 19570, 17791, 19768, 21349, 16012; bean 29653, 17791; groundnut 34595 (2x), 16012 (2x).
	fertilizer_price of 2300 KES/kg set to NA. crop_price and crop_amount_sold set to NA for bean (2700 kg for 4500 KES; 20 kg for 75000 KES), groundnut (360 kg for 60 KES), napier grass and fruit (1 unit for 5000 KES).
	crop_price below 1 KES/kg set to NA: sugarcane (0.004, 0.025), tea (0.32, 0.34, 0.53) and maize (0.67).
	crop_amount_sold is the total of the household for the crop, for all plots and both seasons of 2017.
	fertilizer_amount, OM_amount: for the plot, for the whole year; relative to the plot size. Includes all crops on the plot.
	fertilizer_amount and lime are NA for plots with fertilizer and lime, because there is one total amount.
	age, sex, education, occupation and farming_years are for the household head.
	market_timeto and field_distance are in minutes of walking. market_timeto is for the local market.
	adm2 'Shinyula' is Matungu. The locations (Matungu, Mayoni) are there, and the data paper lists Matungu, not Shinyalu.
	Coordinates of Kamoi, Chepkwekwen, Maraba and Ekomero were 50 to 135 km outside the sub-county and were replaced.
	Not processed: reasons for and challenges of practices, years since and proportion of plot with the practice.
	Not processed: source of inputs, price of manure (unit is not reported), rent, plot description, distances to roads, clinic, electricity.
	Not processed: loan source and amount, type of extension and group, livestock income, other household members.
"

	uri <- "doi:10.7910/DVN/HE6CEM"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIAT;UONBI",
		publication = "doi:10.1038/s41597-020-0374-1",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-03-12",
		carob_effort = NA,
		carob_completion = 85,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[grepl("dta$", ff)]
	r1 <- carobiner::read.dta(f[basename(f) == "Crop_Output.dta"])
	r2 <- carobiner::read.dta(f[basename(f) == "Demographic_Household_Head_Detail.dta"])
	r3 <- carobiner::read.dta(f[basename(f) == "Input_Usage.dta"])
	r4 <- carobiner::read.dta(f[basename(f) == "Main_File.dta"])
	r5 <- carobiner::read.dta(f[basename(f) == "Marketing.dta"])
	r6 <- carobiner::read.dta(f[basename(f) == "Plot_Information.dta"])
	r7 <- carobiner::read.dta(f[basename(f) == "Residue_Use.dta"])
	r8 <- carobiner::read.dta(f[basename(f) == "Livestock_Owned.dta"])
	r9 <- carobiner::read.dta(f[basename(f) == "Livestock_Sold.dta"])
	r10 <- carobiner::read.dta(f[basename(f) == "Group_Membership.dta"])
	# practices by plot
	r11 <- lapply(1:6, \(i) carobiner::read.dta(f[basename(f) == paste0("Practice", i, "_Usage.dta")]))
	r11 <- do.call(rbind, lapply(r11, \(x) data.frame(hhid = x$KEY, plot_id = x$Plot_ID, practice = as.character(x$Practice))))

	acre2ha <- 0.404686

	## crops
	d1 <- data.frame(
		hhid = r1$KEY,
		plot_id = as.character(r1$Plot_ID),
		crop = as.character(r1$Crop),
		# implied by the harvest (kg) and the yield (kg/acre); the same in both seasons
		crop_area = ifelse(r1$YieldS1 > 0, r1$Output_S1 / r1$YieldS1, r1$Output_S2 / r1$YieldS2) * acre2ha
	)
	d1$crop_area[!is.finite(d1$crop_area)] <- NA
	# code 19 has no label
	d1$crop[is.na(d1$crop)] <- "unknown"

	## plots
	d2 <- data.frame(
		hhid = r6$KEY,
		plot_id = as.character(r6$Plot_ID),
		field_size = r6$Plot_Size * acre2ha,
		field_distance = r6$Distance,
		land_tenure = tolower(r6$Tenure),
		crop_manager = tolower(r6$Plot_Manager),
		slope_class = tolower(r6$Plot_Slope),
		soil_texture = gsub("sandy", "sand", tolower(r6$Soil_Type)),
		soil_quality = ifelse(r6$Plot_Fertility == "Yes", "fertile", "not fertile"),
		soil_constraint = ifelse(r6$Soil_Erosion == "Yes", "erosion", "none")
	)
	d2$crop_manager <- gsub("joint\\(hh head and spouse\\)", "household head;spouse", d2$crop_manager)
	d2$crop_manager <- gsub("^employe$", "employee", d2$crop_manager)

	d1 <- merge(d1, d2, by = c("hhid", "plot_id"), all.x = TRUE)

	## other crops on the same plot
	i <- paste(d1$hhid, d1$plot_id)
	n <- ave(d1$crop_area, i, FUN = length)
	total <- ave(d1$crop_area, i, FUN = sum)
	d1$intercropped <- ifelse(n == 1, FALSE, total > d1$field_size * 1.02)

	oldcrops <- c("African Leafy Vegetables", "Bananas", "Beans", "Cabbages", "Cow peas", "Fruit Trees", "Ground Nuts", "Irish Potatoes", "Nappier Grass", "Sukuma Wiki", "Sweat Potatoes")
	newcrops <- c("vegetable", "banana", "common bean", "cabbage", "cowpea", "fruit", "groundnut", "potato", "napier grass", "kale", "sweetpotato")
	d1$crop <- tolower(carobiner::replace_values(d1$crop, oldcrops, newcrops, must_have = FALSE))
	d1$intercrops <- sapply(1:nrow(d1), \(j) paste(sort(setdiff(d1$crop[i == i[j]], d1$crop[j])), collapse = ";"))
	d1$intercrops[!(d1$intercropped %in% TRUE)] <- NA

	## inputs, by plot and year
	ftype <- as.matrix(r3[, paste0("Typ_Fertilizer", 1:4)])
	ftype[ftype == "Dont Know"] <- "unknown"
	ftype[ftype == "Urea"] <- "urea"
	ftype[ftype == "Liming"] <- "lime"
	d3 <- data.frame(
		hhid = r3$KEY,
		plot_id = as.character(r3$Plot_ID),
		fertilizer_used = r3$Use_Inorganic == "Yes",
		fertilizer_type = apply(ftype, 1, \(x) paste(unique(x[!is.na(x) & x != ""]), collapse = ";")),
		fertilizer_amount = r3$TT_Fertilizer_Used,
		fertilizer_cost = r3$TT_Cost_Fertilizer,
		fertilizer_price = r3$TT_Cost_Fertilizer / r3$TT_Fertilizer_Used,
		OM_used = r3$Manure_USe == "Yes",
		OM_amount = r3$Manure_Used
	)
	d3$fertilizer_type[!d3$fertilizer_used] <- "none"
	d3$fertilizer_amount[!d3$fertilizer_used] <- 0
	d3$OM_amount[!d3$OM_used] <- 0
	d3$fertilizer_price[d3$fertilizer_price > 2000] <- NA
	d3$lime_used <- grepl("lime", d3$fertilizer_type)
	d3$fertilizer_amount[d3$lime_used] <- NA

	## practices by plot
	plots <- paste(d3$hhid, d3$plot_id)
	fym <- plots %in% with(r11[r11$practice == "Apply farm yard manure", ], paste(hhid, plot_id))
	compost <- plots %in% with(r11[r11$practice == "Compost Manure", ], paste(hhid, plot_id))
	d3$OM_type <- ifelse(!d3$OM_used, "none", ifelse(fym & compost, "farmyard manure;compost", ifelse(fym, "farmyard manure", ifelse(compost, "compost", "unknown"))))

	mintil <- plots %in% with(r11[r11$practice == "Minimum tillage/ Zero tillage", ], paste(hhid, plot_id))
	d3$land_prep_method <- ifelse(mintil, "minimum tillage", NA)

	p <- r11[r11$practice %in% c("Agroforestry", "Terraces", "Mulching", "Grass strips", "Improved fallowing"), ]
	p <- unique(data.frame(p[, c("hhid", "plot_id")], soil_conservation = tolower(p$practice)))
	p$soil_conservation <- gsub("fallowing", "fallow", p$soil_conservation)
	p <- aggregate(soil_conservation ~ hhid + plot_id, data = p, FUN = \(x) paste(sort(x), collapse = ";"))
	d3 <- merge(d3, p, by = c("hhid", "plot_id"), all.x = TRUE)

	## residue of the crop, by household and crop
	d4 <- data.frame(
		hhid = r7$KEY,
		crop = tolower(carobiner::replace_values(as.character(r7$Residue_Crop), oldcrops, newcrops, must_have = FALSE)),
		residue_left_perc = r7$Proportion_Left,
		residue_use = tolower(r7$Purpose)
	)
	d4 <- d4[!is.na(d4$crop), ]

	## sales by household and crop; kg, but bunches for banana and kale
	d5 <- data.frame(
		hhid = r5$KEY,
		crop = tolower(carobiner::replace_values(as.character(r5$Crop_Sold), oldcrops, newcrops, must_have = FALSE)),
		crop_amount_sold = r5$Sold_Quantity,
		crop_price = r5$Income_Crops / r5$Sold_Quantity
	)
	d5 <- d5[!(d5$crop %in% c("banana", "kale")), ]
	bad <- d5$crop_price > 500 | (d5$crop %in% c("common bean", "groundnut") & d5$crop_price < 5)
	d5$crop_amount_sold[bad] <- NA
	d5$crop_price[bad | d5$crop_price < 1] <- NA

	## households
	d6 <- data.frame(
		hhid = r4$KEY,
		interview_date = as.character(r4$Date),
		adm1 = as.character(r4$County),
		adm2 = as.character(r4$Sub_county),
		adm3 = trimws(as.character(r4$Location)),
		location = trimws(as.character(r4$Sub_location)),
		farming_years = r4$HHyears_farm,
		hh_size = r4$HH_size,
		n_fields = as.integer(r4$Plot_Number),
		market_timeto = r4$I_Local_mkt,
		housing_quality = paste0("walls: ", tolower(r4$W_WallsHse), "; roof: ", tolower(r4$W_Roof)),
		sanitation = tolower(r4$W_Toilet),
		wealth_class = tolower(trimws(r4$WealthCategory)),
		labour_source = tolower(r4$Labour_source),
		hired_labour = grepl("hired", tolower(r4$Labour_source)),
		offfarm_worker = r4$Labour_Tradff == "Yes",
		farmer_group = r4$Group_Membership == "Yes",
		cooperative_member = r4$KEY %in% r10$KEY[r10$Group_ID == "Farmer coops"],
		credit_access = r4$Access_Credit == "Yes",
		extension_access = r4$Access_Extension == "Yes",
		hh_income_source = apply(as.matrix(r4[, paste0("Income_Source", 1:4)]), 1, \(x) paste(trimws(tolower(x[!is.na(x) & x != ""])), collapse = ";"))
	)
	d6$adm2 <- carobiner::replace_values(d6$adm2, c("Shinyula", "Launda"), c("Matungu", "Luanda"))
	d6 <- merge(d6, aggregate(list(farmland = d2$field_size), d2["hhid"], sum), by = "hhid", all.x = TRUE)

	d7 <- data.frame(
		hhid = r2$KEY,
		sex = tolower(r2$HHGender),
		age = r2$HHAge,
		education = tolower(r2$HHEducation_Level),
		occupation = tolower(r2$HHOccupation)
	)

	## one record for each season
	d1 <- merge(d1, d3, by = c("hhid", "plot_id"), all.x = TRUE)
	d1 <- merge(d1, d4, by = c("hhid", "crop"), all.x = TRUE)
	d1 <- merge(d1, d5, by = c("hhid", "crop"), all.x = TRUE)
	i <- c("hhid", "plot_id", "crop")
	yld <- data.frame(
		hhid = r1$KEY,
		plot_id = as.character(r1$Plot_ID),
		crop = tolower(carobiner::replace_values(as.character(r1$Crop), oldcrops, newcrops, must_have = FALSE))
	)
	yld$crop[is.na(yld$crop)] <- "unknown"
	yld <- rbind(
		data.frame(yld, season = "long rains", yield = r1$YieldS1 / acre2ha),
		data.frame(yld, season = "short rains", yield = r1$YieldS2 / acre2ha)
	)
	d <- merge(yld, d1, by = i, all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all = TRUE)
	d <- merge(d, d7, by = "hhid", all.x = TRUE)

	## the harvest of these is in bunches or the crop is not known
	d$yield[d$crop %in% c("banana", "kale", "unknown")] <- NA
	## a harvest of 0: failure, or not grown in that season
	d$yield[which(d$yield == 0)] <- NA
	## not possible; see the notes for the original values
	d$yield[(d$crop == "maize" & d$yield > 15000) | (d$crop == "common bean" & d$yield > 15000) | (d$crop == "groundnut" & d$yield > 15000)] <- NA

	## amounts per ha
	d$fertilizer_amount <- d$fertilizer_amount / d$field_size
	d$fertilizer_cost <- d$fertilizer_cost / d$field_size
	d$OM_amount <- d$OM_amount / d$field_size
	# only for plots with a single product; the amounts of the products are not known for the other plots
	Ncontent <- c(none = 0, urea = 0.46, CAN = 0.26, DAP = 0.18)
	Pcontent <- c(none = 0, urea = 0, CAN = 0, DAP = 0.201)
	d$N_fertilizer <- as.vector(d$fertilizer_amount * Ncontent[d$fertilizer_type])
	d$P_fertilizer <- as.vector(d$fertilizer_amount * Pcontent[d$fertilizer_type])
	d$K_fertilizer <- ifelse(is.na(d$N_fertilizer), NA, 0)

	parts <- c(cabbage = "leaves", cassava = "roots", `common bean` = "seed", cowpea = "seed", banana = "fruit", fruit = "fruit", groundnut = "seed", kale = "leaves", maize = "grain", millet = "grain", `napier grass` = "aboveground biomass", potato = "tubers", sorghum = "grain", sugarcane = "stems", sweetpotato = "roots", tea = "leaves", vegetable = "leaves")
	d$yield_part <- as.vector(parts[d$crop])
	d$yield_isfresh <- TRUE

	## coordinates by sub-location, as provided by the first contributor
	geo <- data.frame(
		location = c("Mayoni", "Shieywe", "Ivola", "Makale", "Ebukhala", "Chagenda", "Tombo", "Kamasha", "Kidundu", "Bukulunya",
			"Eshirombe", "Mambai", "Emusutswi", "Masana", "Emukaya", "Emmutsa", "Ebusiralo", "Matioli", "Mukaya", "Malekha",
			"Matungu", "Shikomoli", "Gisambayi", "Ikumba", "Makunga", "Shivanga", "Sirungai", "Ebusundi", "Wodanga", "Eluche",
			"Ebukutenga", "Shianda", "Galona", "Municipality", "Khaimba", "Shibiriri", "Emusonga", "Wekhomo", "Hamutua", "Izava north"),
		longitude = c(34.4433, 34.7491, 34.7819, 34.6303, 34.6070, 34.6777, 34.8270, 34.5060, 34.7064, 34.7420,
			34.5854, 34.7847, 34.6703, 34.7089, 34.6210, 34.6110, 34.6080, 34.6141, 34.6810, 34.7890,
			34.4620, 34.7840, 34.7494, 34.7300, 34.6006, 34.8380, 34.9300, 34.6350, 34.7884, 34.5296,
			34.5199, 34.5690, 34.7615, 34.7500, 34.6096, 34.4877, 34.7518, 34.6320, 34.8301, 34.7407),
		latitude = c(0.3815, 0.3035, 0.0415, 0.2540, 0.0075, 0.0004, 0.5610, 0.2927, 0.0489, 0.1070,
			0.1834, 0.0910, 0.1168, -0.0030, 0.2329, 0.0196, 0.0303, 0.2052, 0.0563, 0.4580,
			0.3890, 0.0518, 0.0525, 0.0551, 0.2913, 0.5520, 0.5495, 0.0288, 0.1103, 0.3346,
			0.1301, 0.3215, 0.0485, 0.2969, 0.3320, 0.3334, 0.2830, 0.0311, 0.5702, 0.1021)
	)
	geo$geo_source <- "source not recorded"
	d <- merge(d, geo, by = "location", all.x = TRUE)
	# towns of Kakamega and Vihiga for the other sub-locations
	i <- is.na(d$longitude)
	d$longitude[i] <- ifelse(d$adm1[i] == "Kakamega", 34.7510, 34.6950)
	d$latitude[i] <- ifelse(d$adm1[i] == "Kakamega", 0.2823, 0.0404)
	d$geo_source[i] <- "county capital; source not recorded"
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- ifelse(i, ifelse(d$adm1 == "Kakamega", 40000, 20000), NA)

	d$country <- "Kenya"
	d$currency <- "KES"
	d$planting_date <- "2017"
	d$survey_year <- 2018L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# a single survey of households in two adjacent counties
	d$trial_id <- "1"

	## livestock
	a <- data.frame(hhid = r8$KEY, animal = tolower(r8$Livestock_ID), heads = r8$livestock_number, purpose = tolower(r8$livestock_reason))
	b <- data.frame(hhid = r9$KEY, animal = tolower(r9$Livestock_ID), heads_sold = r9$Number_Sold, animal_price = r9$UnitPrice)
	long <- merge(a, b, by = c("hhid", "animal"), all = TRUE)

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
