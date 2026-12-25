# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# years_grown: number of years that the household has grown the variety
# altitude_class: altitude category of the village, as recorded in the source (high, mid, low)

carob_script <- function(path) {

"
Tracking Improved Varieties in South Asia (TRIVSA)

To devise practical means for the regular monitoring of variety diffusion and for the generation of widely accessible databases on rice varietal improvement in South Asia.
"

issues <- "
	There is no yield for Bangladesh, India and Nepal; these records have the area, variety and management of each plot.
	The crop year is not given for Chhattisgarh. It is taken as 2010, the year of the community survey.
	Excel swapped the day and month of the interview dates in Bhutan (all interviews are from January to May 2011).
	The unit of the fertilized area in Bhutan is not given; it is taken as acre, as for the other areas.
	Coordinates of Nepal and Bhutan are approximate; the names of their districts were not checked against GADM.
	Some plots in Chhattisgarh are very large (up to 32 ha).
"

notes <- "
	Household surveys of rice varieties in Bangladesh (2011-12), Nepal (2009-10 and 2010-11), India (2010-11 and 2011-12) and Bhutan (2010).
	One record for each plot, season and variety; in Bhutan one record for each improved variety of a household.
	Fallow plots (17) and repeated rows (5) were removed.
	Areas are in ha in the source; the notes on acre and decimal refer to the original data.
	Boro, rabi and spring rice is dated in the second year of the crop year.
	stress is from the comments of the farmers, which are mostly from Odisha.
	Fertilizer in Bhutan is by household. It is used if one improved variety was grown, or if it was for all varieties.
	Rates above 300 kg N/ha or 100 kg P/ha are NA.
	NOT PROCESSED: community, expert and researcher surveys, list of released varieties, reasons for (dis)adoption, preferred traits, rice sales and income.
	NOT PROCESSED: area of traditional rice in Bhutan (no variety or yield), manure in baskets and tractor loads.
"

	uri <- "doi:10.7910/DVN/26301"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = "TRIVSA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "HH survey-Data.xlsx"]
	f2 <- ff[basename(ff) == "Bhutan HH survey-Data.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Varieties", skip=5, col_names=FALSE, guess_max=100000)
	r2 <- carobiner::read.excel(f1, sheet="Basic-Land profile", skip=4, guess_max=100000)
	r3 <- carobiner::read.excel(f2, sheet="Landhold&MVs", skip=4, guess_max=100000)
	r4 <- carobiner::read.excel(f2, sheet="Farming practices", skip=3, guess_max=100000)

	names(r1) <- c("State", "RespNo", "Zone", "District", "Block", "Village", "Resp", "Parcel", "Plot", "Subplot",
		"Landtype", "Irrig", "Season", "Variety", "RelYear", "RelComment", "MVTV", "Area", "CEMethod", "YrsGrown",
		"SeedSrc", "Comment", "Variety_orig")

	## Bangladesh, India, Nepal
	r1 <- unique(r1[!is.na(r1$Variety), ])
	## the names of the parcels are replaced by numbers
	parcel <- unique(r1[, c("State", "RespNo", "Parcel")])
	parcel$nr <- ave(seq_len(nrow(parcel)), parcel$State, parcel$RespNo, FUN=seq_along)
	r1 <- merge(r1, parcel, by=c("State", "RespNo", "Parcel"))

	crop_year <- data.frame(
		State = c("Bangladesh", "Chhattisgarh", "Nepal (Eastern)", "Nepal (Western)", "Orissa", "West Bengal"),
		year = c(2011, 2010, 2010, 2009, 2010, 2011)
	)
	r1 <- merge(r1, crop_year, by="State")

	hh <- data.frame(
		State = r2$Country,
		RespNo = r2$RespNo,
		sex = tolower(r2$Sex),
		age = as.numeric(r2$Age),
		education_years = as.numeric(r2$Educ),
		farming_experience = as.numeric(r2$Farming)
	)
	r1 <- merge(r1, hh, by=c("State", "RespNo"), all.x=TRUE)

	note <- tolower(r1$Comment)
	stress <- cbind(
		ifelse(grepl("drought", note), "drought", NA),
		ifelse(grepl("submergence|flood|embankment", note), "flood", NA),
		ifelse(grepl("insect|gall midge", note), "pests", NA),
		ifelse(grepl("disease", note), "disease", NA),
		ifelse(grepl("hail", note), "hail", NA),
		ifelse(grepl("elephant", note), "wild animals", NA),
		ifelse(grepl("salinity", note), "soil salinity", NA)
	)
	stress <- apply(stress, 1, \(i) paste(i[!is.na(i)], collapse=";"))
	water <- ifelse(grepl("canal and tubewell", note), "canal;groundwater",
		ifelse(grepl("canal", note), "canal", ifelse(grepl("tubewell", note), "groundwater", NA)))

	d1 <- data.frame(
		state = ifelse(grepl("^Nepal", r1$State), "Nepal", r1$State),
		district = r1$District,
		location = paste0(r1$Village, ", ", r1$Block),
		hhid = paste(r1$State, r1$RespNo, sep="-"),
		field_id = paste(r1$nr, r1$Plot, r1$Subplot, sep="-"),
		season = tolower(r1$Season),
		planting_date = as.character(r1$year + (r1$Season %in% c("Boro", "Rabi", "Spring"))),
		landscape_position = tolower(gsub(", ", ";", r1$Landtype)),
		irrigated = grepl("irrigated", tolower(r1$Irrig)),
		irrigation_source = water,
		variety = trimws(r1$Variety),
		variety_type = c(MV="improved", TV="traditional")[r1$MVTV],
		variety_release_year = as.integer(ifelse(r1$RelYear == "no year reported", NA, r1$RelYear)),
		years_grown = as.numeric(r1$YrsGrown),
		seed_source = tolower(r1$SeedSrc),
		field_size = r1$Area,
		planting_method = c(TPR="transplanting", DSR="direct seeding", WSR="direct seeding")[r1$CEMethod],
		stress = ifelse(stress == "", NA, stress),
		sex = r1$sex,
		age = r1$age,
		education_years = r1$education_years,
		farming_experience = r1$farming_experience,
		yield = NA_real_
	)
	d1$season[d1$season == "aus"] <- "early wet"
	d1$location <- gsub(", NA$", "", d1$location)
	d1$field_id <- gsub("-NA", "", d1$field_id)

	## Bhutan. Area in acre, yield in kg/acre
	acre <- 0.40468564
	r3 <- r3[!is.na(r3$RespNo), ]
	r3$farmland <- rowSums(cbind(r3$RAreaOwn, r3$RAreaSIn, -r3$RAreaSOut, r3$Dryland, r3$Orchard, r3$KGarden), na.rm=TRUE) * acre
	d2 <- lapply(1:4, \(i) data.frame(
		RespNo = r3$RespNo,
		state = "Bhutan",
		district = r3$DZ,
		location = paste0(r3$Village, ", ", r3$Geog),
		hhid = paste("Bhutan", r3$RespNo, sep="-"),
		altitude_class = tolower(r3$Altitude),
		planting_date = "2010",
		variety = trimws(r3[[paste0("Variety", i)]]),
		variety_type = "improved",
		field_size = as.numeric(r3[[paste0("Area", i)]]) * acre,
		yield = as.numeric(r3[[paste0("Yield", i)]]) / acre,
		sex = tolower(r3$Sex),
		age = as.numeric(r3$Age),
		farmland = ifelse(r3$farmland > 0, r3$farmland, NA)
	))
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$variety), ]
	d2$nvar <- ave(d2$RespNo, d2$RespNo, FUN=length)

	## fertilizer, up to 3 types for each household
	fert <- lapply(1:3, \(i) data.frame(
		RespNo = r4$RespNo,
		type = toupper(r4[[paste0("NutType", i)]]),
		quantity = as.numeric(r4[[paste0("NutQty", i)]]),
		unit = r4[[paste0("Unit", i)]],
		area = as.numeric(r4[[paste0("NutArea", i)]]) * acre,
		target = tolower(r4[[paste0("NutVar", i)]])
	))
	fert <- do.call(rbind, fert)
	fert <- fert[!is.na(fert$RespNo) & !is.na(fert$type), ]
	fert$rate <- ifelse(fert$unit %in% c("kg", "lg") & fert$area > 0, fert$quantity / fert$area, NA)
	fert$general <- is.na(fert$target) | fert$target == "all varieties"

	content <- data.frame(
		type = c("FYM", "MOP", "SSP", "SUPHALA", "UREA"),
		fertilizer_type = c(NA, "KCl", "SSP", "NPK", "urea"),
		N = c(0, 0, 0, 0.15, 0.46),
		P = c(0, 0, 0.16, 0.15, 0) * 0.4364,
		K = c(0, 0.60, 0, 0.15, 0) * 0.8301
	)
	fert <- merge(fert, content, by="type")
	fert$mineral <- fert$type != "FYM"
	fert$N <- ifelse(fert$mineral, fert$N * fert$rate, 0)
	fert$P <- ifelse(fert$mineral, fert$P * fert$rate, 0)
	fert$K <- ifelse(fert$mineral, fert$K * fert$rate, 0)
	npk <- aggregate(cbind(N, P, K) ~ RespNo, fert, sum, na.action=na.pass)
	names(npk) <- c("RespNo", "N_fertilizer", "P_fertilizer", "K_fertilizer")
	ftype <- aggregate(fertilizer_type ~ RespNo, fert, \(x) paste(sort(unique(x)), collapse=";"))
	om <- aggregate(cbind(OM_used = !mineral, general) ~ RespNo, fert, \(x) c(any(x), all(x)))
	om <- data.frame(RespNo=om$RespNo, OM_used=om$OM_used[,1] == 1, general=om$general[,2] == 1)
	fert <- merge(merge(npk, ftype, by="RespNo", all=TRUE), om, by="RespNo", all=TRUE)
	fert$fertilizer_type[is.na(fert$fertilizer_type)] <- "none"
	none <- r4$RespNo[r4[["Nutrient?"]] %in% "No"]
	none <- none[!is.na(none) & !(none %in% fert$RespNo)]
	fert <- rbind(fert, data.frame(RespNo=none, N_fertilizer=rep(0, length(none)), P_fertilizer=0, K_fertilizer=0,
		fertilizer_type="none", OM_used=FALSE, general=TRUE))
	fert$OM_type <- ifelse(fert$OM_used, "farmyard manure", "none")

	## impossible rates, probably because the fertilized area is wrong
	i <- which(fert$N_fertilizer > 300 | fert$P_fertilizer > 100)
	fert[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA

	d2 <- merge(d2, fert, by="RespNo", all.x=TRUE)
	i <- which(d2$nvar > 1 & !d2$general)
	d2[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_type", "OM_used", "OM_type")] <- NA
	d2$RespNo <- d2$nvar <- d2$general <- NULL

	d <- carobiner::bindr(d1, d2)

	geo <- data.frame(
		state = c(rep("Orissa", 29), rep("West Bengal", 17), rep("Chhattisgarh", 8), rep("Bangladesh", 18), rep("Nepal", 29), rep("Bhutan", 8)),
		district = c(
			"Angul", "Balangir", "Balasore", "Baragarh", "Bhadrak", "Boudh", "Cuttack", "Deogarh", "Dhenkanal",
			"Gajapati", "Ganjam", "Jagatsinghpur", "Jajpur", "Jharsuguda", "Kalahandi", "Kandhamal", "Kendrapara",
			"Keonjhar", "Khurda", "Koraput", "Mayurbhanj", "Nawapara", "Nawarangpur", "Nayagarh", "Puri", "Rayagada",
			"Sambalpur", "Sonpur", "Sundergarh", "Bankura", "Birbhum", "Burdwan", "Coochbehar", "East Medinipur",
			"Hooghly", "Howrah", "Jalpaiguri", "Malda", "Murshidabad", "Nadia", "North 24 Paraganas", "North Dinajpur",
			"Purulia", "South 24 paraganas", "South Dinajpur", "West Medinipur", "Bastar", "Bilaspur", "Damtari",
			"Kanker", "Kawardha", "Raipur", "Rajnandgaun", "Surguja", "Barisal", "Dinajpur", "Faridpur", "Feni",
			"Habigonj", "Jamalpur", "Jessore", "Khulna", "Kishoregonj", "Kushtia", "Mymensingh", "Noakhali", "Patuakhali",
			"Rajshahi", "Rangpur", "Satkhira", "Sylhet", "Tangail", "Baglung", "Bara", "Bardia", "Bhaktapur", "Chitwan",
			"Dailekh", "Dang", "Dhading", "Dhankuta", "Dhanusa", "Gorkha", "Jhapa", "Jumla", "Kaski", "Kavre", "Lamjung",
			"Mahottari", "Morang", "Myagdi", "Nawalparasi", "Nuwakot", "Parbat", "Rupandehi", "Sankhuwasava", "Sarlahi",
			"Sindhuli", "Surkhet", "Tanahun", "Udayapur", "Mongar", "Paro", "Punakha", "Samtsi", "Serpang", "Tashigang",
			"Thimphu", "Wangdue"
		),
		adm1 = c(
			"Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha",
			"Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha",
			"Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "Odisha", "West Bengal", "West Bengal",
			"West Bengal", "West Bengal", "West Bengal", "West Bengal", "West Bengal", "West Bengal", "West Bengal",
			"West Bengal", "West Bengal", "West Bengal", "West Bengal", "West Bengal", "West Bengal", "West Bengal",
			"West Bengal", "Chhattisgarh", "Chhattisgarh", "Chhattisgarh", "Chhattisgarh", "Chhattisgarh", "Chhattisgarh",
			"Chhattisgarh", "Chhattisgarh", "Barisal", "Rangpur", "Dhaka", "Chittagong", "Sylhet", "Mymensingh", "Khulna",
			"Khulna", "Dhaka", "Khulna", "Mymensingh", "Chittagong", "Barisal", "Rajshahi", "Rangpur", "Khulna", "Sylhet",
			"Dhaka", NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
			NA, NA, NA, NA, "Mongar", "Paro", "Punakha", "Samtse", "Sarpang", "Trashigang", "Thimphu", "Wangdue Phodrang"
		),
		adm2 = c(
			"Anugul", "Balangir", "Baleshwar", "Bargarh", "Bhadrak", "Bauda", "Cuttack", "Debagarh", "Dhenkanal",
			"Gajapati", "Ganjam", "Jagatsinghapur", "Jajapur", "Jharsuguda", "Kalahandi", "Kandhamal", "Kendrapara",
			"Kendujhar", "Khordha", "Koraput", "Mayurbhanj", "Nuapada", "Nabarangapur", "Nayagarh", "Puri", "Rayagada",
			"Sambalpur", "Subarnapur", "Sundargarh", "Bankura", "Birbhum", "Barddhaman", "Koch Bihar", "Purba Medinipur",
			"Hugli", "Haora", "Jalpaiguri", "Maldah", "Murshidabad", "Nadia", "North 24 Parganas", "Uttar Dinajpur",
			"Puruliya", "South 24 Parganas", "Dakshin Dinajpur", "Pashchim Medinipur", "Bastar", "Bilaspur", "Dhamtari",
			"Uttar Bastar Kanker", "Kabeerdham", "Raipur", "Rajnandgaon", "Surguja", "Barisal", "Dinajpur", "Faridpur",
			"Feni", "Habiganj", "Jamalpur", "Jessore", "Khulna", "Kishoreganj", "Kushtia", "Mymensingh", "Noakhali",
			"Patuakhali", "Rajshahi", "Rangpur", "Satkhira", "Sylhet", "Tangail", NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
			NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA
		),
		adm3 = c(
			NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
			NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
			NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, "Baglung", "Bara", "Bardia",
			"Bhaktapur", "Chitwan", "Dailekh", "Dang", "Dhading", "Dhankuta", "Dhanusha", "Gorkha", "Jhapa", "Jumla",
			"Kaski", "Kavrepalanchok", "Lamjung", "Mahottari", "Morang", "Myagdi", "Nawalparasi", "Nuwakot", "Parbat",
			"Rupandehi", "Sankhuwasabha", "Sarlahi", "Sindhuli", "Surkhet", "Tanahun", "Udayapur", NA, NA, NA, NA, NA, NA,
			NA, NA
		),
		longitude = c(
			84.952, 83.162, 86.86, 83.562, 86.593, 83.995, 85.461, 84.739, 85.598, 84.173, 84.699, 86.319, 86.116, 84.011,
			83.034, 84.072, 86.525, 85.665, 85.498, 82.594, 86.393, 82.523, 82.285, 85.046, 85.627, 83.581, 84.152,
			83.845, 83.926, 87.202, 87.693, 87.896, 89.443, 87.749, 88.013, 88.034, 88.728, 88.11, 88.372, 88.561, 88.657,
			87.965, 86.295, 88.389, 88.55, 87.239, 81.847, 82.05, 81.709, 80.978, 81.238, 81.805, 80.69, 83.162, 90.25,
			88.725, 89.872, 91.402, 91.432, 89.778, 89.126, 89.332, 90.928, 89.025, 90.416, 91.119, 90.498, 88.598,
			89.263, 89.138, 91.958, 90.002, 83.25, 85.05, 81.4, 85.42, 84.43, 81.68, 82.4, 84.95, 87.32, 85.98, 84.8,
			87.92, 82.2, 84, 85.65, 84.4, 85.8, 87.5, 83.45, 83.95, 85.25, 83.7, 83.42, 87.25, 85.55, 85.92, 81.6, 84.25,
			86.65, 91.22, 89.33, 89.87, 89.05, 90.4, 91.65, 89.6, 90
		),
		latitude = c(
			21.099, 20.603, 21.514, 21.23, 20.978, 20.638, 20.364, 21.433, 20.829, 19.185, 19.625, 20.185, 20.866, 21.798,
			19.811, 20.126, 20.543, 21.583, 20.046, 18.731, 21.91, 20.534, 19.622, 20.232, 19.825, 19.434, 21.551, 20.849,
			22.056, 23.131, 24.061, 23.406, 26.255, 22.06, 22.91, 22.499, 26.66, 25.097, 24.287, 23.487, 22.805, 25.87,
			23.2, 22.176, 25.383, 22.354, 19.073, 22.413, 20.534, 20.122, 22.113, 21.201, 20.971, 22.946, 22.824, 25.643,
			23.466, 23.021, 24.336, 25, 23.085, 22.502, 24.337, 23.943, 24.722, 22.816, 22.259, 24.415, 25.633, 22.475,
			24.89, 24.376, 28.3, 27.05, 28.35, 27.68, 27.6, 28.88, 28.05, 27.95, 27.02, 26.85, 28.25, 26.6, 29.28, 28.3,
			27.55, 28.25, 26.85, 26.65, 28.55, 27.6, 27.92, 28.2, 27.6, 27.55, 26.98, 27.22, 28.65, 27.95, 26.9, 27.25,
			27.5, 27.7, 27, 26.92, 27.25, 27.65, 27.5
		),
		geo_uncertainty = c(
			76000, 64000, 67000, 107000, 48000, 83000, 89000, 50000, 55000, 55000, 79000, 43000, 53000, 63000, 93000,
			69000, 64000, 92000, 63000, 88000, 82000, 63000, 78000, 61000, 79000, 80000, 78000, 47000, 150000, 71000,
			68000, 122000, 78000, 57000, 58000, 37000, 45000, 52000, 79000, 70000, 141000, 84000, 78000, 77000, 48000,
			82000, 75000, 101000, 63000, 88000, 52000, 50000, 98000, 63000, 45000, 74000, 40000, 32000, 44000, 48000,
			47000, 89000, 43000, 41000, 57000, 89000, 63000, 43000, 40000, 92000, 54000, 50000, 40000, 40000, 50000,
			15000, 50000, 40000, 60000, 50000, 30000, 35000, 60000, 35000, 50000, 40000, 40000, 35000, 35000, 40000,
			50000, 60000, 30000, 25000, 35000, 55000, 35000, 50000, 50000, 40000, 60000, 40000, 40000, 35000, 40000,
			50000, 45000, 50000, 60000
		),
		geo_source = c(rep("GADM", 72), rep("LLM memory", 37))
	)

	d <- merge(d, geo, by=c("state", "district"), all.x=TRUE)
	d$geo_from_source <- FALSE

	d$country <- "India"
	d$country[d$state %in% c("Bangladesh", "Bhutan", "Nepal")] <- d$state[d$state %in% c("Bangladesh", "Bhutan", "Nepal")]
	d$state <- d$district <- NULL

	d$crop <- "rice"
	d$yield_part <- ifelse(is.na(d$yield), NA, "grain")
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
