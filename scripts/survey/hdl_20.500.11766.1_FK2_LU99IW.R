# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# mulch_used: was mulch applied? (logical)

carob_script <- function(path) {

"
Farmer Profiling Data - Ethiopia

In order to assess the impact of the Land Restoration Program, understanding what land restoration options work, where and for whom, there is need to identify the context-specific variables that may influence the performance of the restoration options as well as their uptake. In addition to monitoring the performance of the restoration option being implemented, a registration of the farmers involved in the project was conducted. A standard household survey was used, assessing both the socio-economic and biophysical characteristics of the households. The farmers were from four district of Ethiopia: Boset, Gursum, Samre and Tsaeda Emba. The present dataset includes socio-economical data about 173 households, including general information about the farms. Specific data about agricultural operations, crops, trees and the experimental plots developed inside the project, are part of a separated dataset. NOTE: The coordinates were removed from the dataset in May 2021, in order to comply with GDPR standards. The location details are available on request: please contact the author and explain the purpose of your research.
"

issues <- "
	The crop 'Lekua' (one record, Samre) could not be identified.
	'Adengur' (7 records, Tigray) was taken to be cowpea, but could be another pulse.
	Fertilizer is reported per household ('applied on one hectare'), not by crop.
	The unit of harvests below 10 kg (Tsaeda Emba and Gursum) is probably 100 kg.
"

notes <- "
	Farm size and cultivated area lost their decimal point in the raw data (e.g. 375 for 0.375 ha).
	cropland_used was restored if a decimal shift matched the summed crop areas within 10%, otherwise it is NA.
	farmland was only restored if it was the same number as the cultivated area.
	Yield is set to NA for harvests below 10 kg, areas below 0.01 ha, and one area of 120 ha.
	Yield is also NA for maize, wheat and teff above 8000, 10000 and 5000 kg/ha (one record each).
	'Mix of wheat and barley' is grown and harvested as one product and has a yield.
	The combined harvest of 'Mix of maize and wheat' (one record) is not used as a yield.
	Fertilizer amounts below 5 kg/ha were set to NA; these are probably in units of 100 kg.
	The amount for the farm that used NPK is NA because the grade is not known.
	Manure and compost are by crop, pesticide and herbicide use by household.
	Market distances above 50 km are NA because the decimal point is probably missing.
	NOT PROCESSED: harvests that are zero or were set to NA, use of the crop, trees and tree products.
	NOT PROCESSED: erosion, soil types, climate change, information sources, training, labour and manure costs.
	NOT PROCESSED: fallow (percentages and fractions are mixed), bee hives (2), one dog.
"

	uri <- "hdl:20.500.11766.1/FK2/LU99IW"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=11, minor=0,
		data_organization = "ICRAF;WVI;KUDK",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Blessing Dzuda",
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2026-05-13",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "FP_Data173.csv"]

	r <- read.csv(f, sep=";", na.strings=c("", "NA"), strip.white=TRUE)

	ownership <- cbind(
		ifelse(r$Ownership_Private1 == 1, "private (purchased)", NA),
		ifelse(r$Ownership_Private2 == 1, "private (inherited)", NA),
		ifelse(r$Ownership_Communal == 1, "communal", NA),
		ifelse(r$Ownership_Government == 1, "government", NA),
		ifelse(r$Ownership_SettlementScheme == 1, "settlement scheme", NA),
		ifelse(r$Ownership_Rented == 1, "rented", NA),
		ifelse(r$Ownership_Land_Use_Right == 1, "land use right", NA)
	)
	position <- cbind(
		ifelse(r$Position_Upland == 1, "upland", NA),
		ifelse(r$Position_RidgeCrest == 1, "ridge crest", NA),
		ifelse(r$Position_MidSlope == 1, "mid slope", NA),
		ifelse(r$Position_FootSlope == 1, "foot slope", NA),
		ifelse(r$Position_BottomLand == 1, "bottom land", NA)
	)
	collapse <- function(x) {
		x <- paste(unique(stats::na.omit(x)), collapse=";")
		if (x == "") NA else x
	}
	income <- c(Agriculture1="own farm", Agriculture2="farm labour", Business1="formal business", Business2="informal business",
		Formal_Employment="formal employment", Casual_Employment="casual employment", PSNP="safety net programme",
		HABP="household asset building programme", Remittances="remittances")

	# households
	d1 <- data.frame(
		hhid = as.character(r$HH_ID),
		country = r$Country,
		adm1 = ifelse(r$Woreda %in% c("Boset", "Gursum"), "Oromia", "Tigray"),
		woreda = r$Woreda,
		location = r$Watershed,
		interview_date = as.character(as.Date(as.character(r$Survey_Date), "%Y%m%d")),
		# "the last season" for a survey in August and September 2017
		planting_date = "2016",
		is_survey = TRUE,
		on_farm = TRUE,
		age = as.numeric(r$Farmer_age),
		farmer_gender = ifelse(r$Farmer_Gender == 1, "male", "female"),
		civil_status = c("single", "married", "divorced", "widowed")[r$Marital_Status],
		is_head = r$Rel_HH_Head == 1,
		# education of the household head, not of the respondent
		education = tolower(gsub("_", " ", r$HH_Head_Edu)),
		hh_size = r$HH_Pop,
		hh_child_18 = r$Num_Children,
		hh_income_source = apply(cbind(income[r$Income_Pri], income[r$Income_Sec]), 1, collapse),
		housing_quality = tolower(gsub("_", " ", r$HouseQuality)),
		hired_labour = r$Labour == 1,
		cooperative_member = r$Farmer_Group == 1,
		land_tenure = apply(ownership, 1, collapse),
		soil_quality = tolower(r$Soil_Qual),
		landscape_position = apply(position, 1, collapse),
		market_name = r$Name_Market,
		market_distance = ifelse(r$Dist_Market > 50, NA, r$Dist_Market),
		residue_prevcrop_used = r$CropRes_Left == 1,
		pesticide_used = r$Pest == 1,
		herbicide_used = r$Herb == 1 | r$Type_Pest1 %in% "2-4D",
		herbicide_product = ifelse(r$Type_Herb1 %in% "2-4D" | r$Type_Pest1 %in% "2-4D", "2,4-D",
			ifelse(r$Type_Herb1 %in% "Palas", "pyroxsulam", ifelse(r$Herb == 1, "unknown", "none"))),
		mulch_used = r$Mulch == 1,
		fertilizer_used = r$Fert == 1,
		crop_rotation = tolower(r$Rotation_Type)
	)

	# areas without a decimal point
	area <- as.matrix(r[, paste0("Area_Crop", 1:6)])
	area[area > 10] <- NA
	sum_area <- rowSums(area, na.rm=TRUE)
	d1$cropland_used <- NA
	for (k in 3:0) {
		x <- r$Cultivated_Area / 10^k
		i <- sum_area > 0 & abs(x - sum_area) <= (0.1 * sum_area)
		d1$cropland_used[i] <- x[i]
	}
	d1$farmland <- ifelse(r$Farm_Size == r$Cultivated_Area, d1$cropland_used, NA)

	# fertilizer (kg/ha)
	type1 <- c(DAP="DAP", NPS="NPS", UREA="urea", NPK="NPK")[r$Type_Fert1]
	type2 <- c(DAP="DAP", NPS="NPS", UREA="urea", NPK="NPK")[r$Type_Fert2]
	d1$fertilizer_type <- apply(cbind(type1, type2), 1, collapse)
	d1$fertilizer_type[!d1$fertilizer_used] <- "none"

	# NPS in Ethiopia is 19-38-0-7S; the grade of the NPK is not known
	fert <- data.frame(
		type = c("DAP", "NPS", "urea", "none", "NPK"),
		N = c(18, 19, 46, 0, NA),
		P = c(46, 38, 0, 0, NA) / 2.29,
		K = c(0, 0, 0, 0, NA),
		S = c(0, 7, 0, 0, NA)
	)
	kg1 <- ifelse(r$Amount_Fert1 < 5, NA, r$Amount_Fert1)
	kg2 <- ifelse(r$Amount_Fert2 < 5, NA, r$Amount_Fert2)
	kg1[is.na(type1)] <- 0
	kg2[is.na(type2)] <- 0
	i1 <- match(ifelse(is.na(type1), "none", type1), fert$type)
	i2 <- match(ifelse(is.na(type2), "none", type2), fert$type)
	d1$N_fertilizer <- (kg1 * fert$N[i1] + kg2 * fert$N[i2]) / 100
	d1$P_fertilizer <- (kg1 * fert$P[i1] + kg2 * fert$P[i2]) / 100
	d1$K_fertilizer <- (kg1 * fert$K[i1] + kg2 * fert$K[i2]) / 100
	d1$S_fertilizer <- (kg1 * fert$S[i1] + kg2 * fert$S[i2]) / 100
	i <- is.na(type1) & is.na(type2) & d1$fertilizer_used
	d1[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")] <- NA

	# crops
	d2 <- lapply(1:6, function(i) {
		data.frame(
			hhid = as.character(r$HH_ID),
			crop_name = tolower(r[[paste0("Type_Crop", i)]]),
			variety_type = tolower(r[[paste0("Variety_Crop", i)]]),
			field_size = r[[paste0("Area_Crop", i)]],
			production = r[[paste0("Yield_Crop", i)]],
			manure = tolower(r$Crop_Manure),
			compost = tolower(r$Crop_Compost),
			FyM = r$FyM,
			Compost = r$Compost
		)
	})
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$crop_name), ]
	d2$variety_type <- gsub("imrpoved", "improved", d2$variety_type)
	d2$field_size[d2$field_size > 10] <- NA

	d2$yield <- d2$production / d2$field_size
	d2$yield[d2$production < 10 | d2$field_size < 0.01] <- NA

	# "barbare" is berbere (chili pepper), "birshin" is lentil and "demhay" is barley
	crops <- c("adengur"="cowpea", "barbare"="chili pepper", "barely"="barley", "beans"="faba bean", "birshin"="lentil",
		"cereals"="cereal", "cowpeas"="cowpea", "demhay"="barley", "field peas"="pea", "groundnuts"="groundnut",
		"legumes"="legume", "lekua"="unknown", "lentils"="lentil", "mix of maize and wheat"="maize;wheat",
		"mix of wheat and barely"="wheat;barley", "mix of wheat and barley"="wheat;barley", "peas"="pea",
		"pepper"="chili pepper", "vegatables"="vegetable", "vegetables"="vegetable")
	i <- match(d2$crop_name, names(crops))
	d2$crop <- ifelse(is.na(i), d2$crop_name, crops[i])
	mixed <- grepl(";", d2$crop)
	d2$intercrop_type <- ifelse(mixed, "mixed", NA)

	# a combined harvest of maize and wheat is not a yield. Wheat with barley (hanfets) is a single product
	d2$yield[d2$crop == "maize;wheat"] <- NA

	# implausibly high
	limit <- c(maize=8000, wheat=10000, teff=5000)[d2$crop]
	d2$yield[!is.na(limit) & !is.na(d2$yield) & (d2$yield > limit)] <- NA

	d2$yield_part <- c(barley="grain", cereal="grain", chickpea="seed", "chili pepper"="fruit", coffee="seed", cowpea="seed",
		"faba bean"="seed", groundnut="seed", lentil="seed", maize="grain", "maize;wheat"="grain", onion="bulbs", carrot="roots",
		pea="seed", potato="tubers", sorghum="grain", teff="grain", tomato="fruit", wheat="grain", "wheat;barley"="grain")[d2$crop]
	d2$yield_isfresh <- TRUE

	# manure and compost are reported for named crops
	received <- function(name, used, applied) {
		used <- gsub("meaze", "maize", used)
		name <- gsub("mix of wheat and barley", "wheat|barley", name)
		out <- mapply(function(n, u) {grepl(paste0("all crops|", n), u)}, name, used)
		out[grepl("cereals", used) & (name %in% c("barley", "maize", "sorghum", "teff", "wheat"))] <- TRUE
		out[is.na(used)] <- NA
		out[applied == 0] <- FALSE
		unname(out)
	}
	fym <- received(d2$crop_name, d2$manure, d2$FyM)
	cmp <- received(d2$crop_name, d2$compost, d2$Compost)
	d2$OM_used <- fym | cmp
	d2$OM_type <- ifelse(fym & cmp, "farmyard manure;compost", ifelse(fym, "farmyard manure", ifelse(cmp, "compost", "none")))
	d2 <- d2[, c("hhid", "crop", "intercrop_type", "variety_type", "field_size", "yield", "yield_part", "yield_isfresh", "OM_used", "OM_type")]

	# rotations: "-" separates crops in a sequence, "|" separates different rotations
	rot <- c("mix of wheat and barely"="wheat_barley", "sorghum mix with legumes?"="sorghum_legume",
		"barley \\(legumes cultivated +like +chickpea\\)"="barley;chickpea", "rotated with legumes"="legume",
		"solanacea spp"="vegetable", "barely"="barley", "vegatables"="vegetable", "vegetables"="vegetable",
		"cereals"="cereal", "legumes"="legume", "groundnuts"="groundnut", "cowpeas"="cowpea", "peas"="pea", "beans"="faba bean")
	d1$crop_rotation <- gsub(" *- *", ";", d1$crop_rotation)
	d1$crop_rotation <- gsub(" *\\| *", "#", d1$crop_rotation)
	for (i in seq_along(rot)) d1$crop_rotation <- gsub(names(rot)[i], rot[i], d1$crop_rotation)

	# approximate locations of the woredas, with the names used by GADM
	geo <- data.frame(
		woreda = c("Gursum", "Boset", "Samre", "Tsaeda Emba"),
		adm2 = c("Misraq Harerge", "Misraq Shewa", "Debubawi", "Misraqawi"),
		adm3 = c("Gursum", "Boset", "Saharti Samre", "Saesie Tsaedaemba"),
		longitude = c(42.4008, 39.4554, 39.2091, 39.6667),
		latitude = c(9.353, 8.5748, 13.1882, 14.25),
		geo_uncertainty = 25000,
		geo_source = "unknown",
		geo_from_source = FALSE
	)
	d1 <- merge(d1, geo, by="woreda", all.x=TRUE)
	d1$woreda <- NULL
	d <- merge(d1, d2, by="hhid", all.x=TRUE)

	# number of adult and young animals
	dlong <- lapply(1:6, function(i) {
		data.frame(
			hhid = as.character(r$HH_ID),
			animal = tolower(r[[paste0("Livestock", i, "_Type")]]),
			heads = r[[paste0("Livestock", i, c("num_Adult", "Num_Adult")[(i > 1) + 1])]] + r[[paste0("Livestock", i, "Num_Young")]]
		)
	})
	dlong <- do.call(rbind, dlong)
	dlong <- dlong[!is.na(dlong$heads) & !(dlong$animal %in% c("beekeeping", "dog")), ]
	dlong <- dlong[dlong$heads > 0, ]
	dlong <- stats::aggregate(heads ~ hhid + animal, dlong, sum)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
