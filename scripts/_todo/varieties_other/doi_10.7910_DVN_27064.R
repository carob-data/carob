# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# milling_recovery: milled rice as a percentage of rough rice (%)


carob_script <- function(path) {

"
Baby Trial Monitoring Survey of Participatory Varietal Selection under STRASA

To evaluate the performance of stress-tolerant varieties in farmer's field and compared it with the common varieties (local check).
"

issues <- "
	The general information says 2009 for all farms, but 258 records of Bangladesh have dates in 2006 or 2011.
	In Bangladesh, farms 1 to 96 (244 records) have no general information, and thus no location.
	Plot areas in Bangladesh (1 to 288) are probably in decimals (33 = 1 bigha), not in m2; they are set to NA.
	Type of stress 3 is sodicity in the codebook, but drought in the questionnaire (see the notes).
	Yield is probably reported by the farmers; the moisture content is not known.
	86 records could not be linked to the trial details, 44 of these because there is no variety name.
	VARTYPE 2 (22 records in Bangladesh) is not explained.
"

notes <- "
	On-farm baby trials of STRASA: each farmer compares one to three new rice varieties with a local variety.
	Yield and ranking are linked to the trial details by farm and variety, and to the farm characteristics by farm.
	Variety names that are spelled in different ways are harmonized with a table.
	Stress 3 is drought in Bangladesh (Rajshahi, Chapai Nawabganj, Naogaon) and sodicity in India (Faizabad, Unnao).
	The stress is the type of area for which the varieties were selected; flood is what the farmer reported.
	Zero yields are kept if the crop was reported as 100% damaged, and are otherwise NA.
	Milling recovery of 0.66 is changed to 66.
	Plot areas above 1 ha are set to NA.
	Sowing years that differ from the year of transplanting are corrected.
	Transplanting dates less than 5 or more than 100 days after sowing are set to NA.
	Coordinates are centroids of districts from GADM.
	Missing: fertilizer rates, the moisture of the yield, and the actual harvest date.
	NOT PROCESSED: farmer ratings compared to the local variety (files 4 and 5), submergence and salinity details,
	seed distribution, technology tracking, remarks, and the expected harvest date (day and month are often mixed up).
"

	uri <- "doi:10.7910/DVN/27064"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=2,
		data_organization = "IRRI",
		publication = NA,
		project = "STRASA",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "yield;milling_recovery;rank_score",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f1 <- ff[basename(ff) == "1. General information.xlsx"]
	f2 <- ff[basename(ff) == "2. Trial details.xlsx"]
	f3 <- ff[basename(ff) == "3.1 Submergence condition.xlsx"]
	f4 <- ff[basename(ff) == "6. Overall performance.xlsx"]

	r1 <- carobiner::read.excel(f1, na=c("", "."))
	r2 <- carobiner::read.excel(f2, na=c("", "."))
	r3 <- carobiner::read.excel(f3, na=c("", "."))
	r4 <- carobiner::read.excel(f4, na=c("", "."))

	# key: name in lower case, without spaces and punctuation
	vars <- data.frame(
		key = c("betgati", "br11", "br11check", "br11sub1", "br78735nils51", "br78735nils51hr6", "cn10399", "en10399",
			"gitanjali", "geetanjali", "gutisarna", "iet4094", "khitish", "ir498307",
			"ir64sub1", "ir85260769", "ir8526066769", "ir8526066769gaz", "ir8526066769gaz2", "jalkanwar", "jotibalam",
			"jotaibalam", "mahsurisub1", "masurisub1", "monoharsali", "monohersali", "nacpachi", "nakpaci", "nasirsail",
			"ndr359", "ndr8002", "or21625", "rau750541", "rau7590541", "rau759541", "sambamahsurisub1", "sambamashurisub1",
			"sambamasurisub1", "sambhasub1", "sarna", "sarnabasuri", "swarnamasuri", "swarnamahsuri", "swarnasub1"),
		variety = c("Betguti", "BR11", "BR11", "BR11-Sub1", "BR7873-5(nils)-51-HR6", "BR7873-5(nils)-51-HR6", "CN1039-9", "CN1039-9",
			"Geetanjali", "Geetanjali", "Guti Swarna", "Khitish", "Khitish", "IR49830-7",
			"IR64-Sub1", "IR85260-66-769", "IR85260-66-769", "IR85260-66-769-Gaz2", "IR85260-66-769-Gaz2", "Jalkuwari", "Jotaibalam",
			"Jotaibalam", "Mahsuri-Sub1", "Mahsuri-Sub1", "Monohar Sali", "Monohar Sali", "Nacpachi", "Nacpachi", "Nazirsail",
			"NDR 359", "NDR 8002", "OR 2162-5", "RAU-759-5-41", "RAU-759-5-41", "RAU-759-5-41", "Samba Mahsuri-Sub1", "Samba Mahsuri-Sub1",
			"Samba Mahsuri-Sub1", "Samba Mahsuri-Sub1", "Swarna", "Swarna Mahsuri", "Swarna Mahsuri", "Swarna Mahsuri", "Swarna-Sub1")
	)

	d <- data.frame(
		country = r4$COUNTRY,
		farm = r4$RESPNO,
		record_id = 1:nrow(r4),
		original_name = trimws(r4$VARNAME),
		key = gsub("[^a-z0-9]", "", tolower(r4$VARNAME)),
		variety_type = ifelse(r4$VARTYPE == 1, "stress-tolerant", ifelse(r4$VARTYPE == 0, "local", NA)),
		yield = r4$GRNYLDKGHA,
		milling_recovery = r4$MILRECPER,
		rank_men = as.integer(r4$MALERANK),
		rank_women = as.integer(r4$FEMRANK),
		damaged = grepl("100% (seedling )?damage", r4$MREM1, ignore.case=TRUE)
	)
	d <- merge(d, vars, by="key", all.x=TRUE)
	d$variety <- ifelse(is.na(d$variety), d$original_name, d$variety)
	d$original_name <- d$key <- NULL

	i <- which(d$milling_recovery < 1)
	d$milling_recovery[i] <- d$milling_recovery[i] * 100

	trial <- data.frame(
		country = r2$COUNTRY,
		farm = r2$RESPNO,
		original_name = trimws(r2$VARNAME),
		key = gsub("[^a-z0-9]", "", tolower(r2$VARNAME)),
		plot_area = r2$AREA,
		ESTMETH = r2$ESTMETH,
		planting_date = as.character(as.Date(r2$DTSOWN)),
		transplanting_date = as.character(as.Date(r2$DTTRANS)),
		crop_loss = grepl("100%|total crop damage", r2$REMARKS, ignore.case=TRUE)
	)
	trial <- merge(trial, vars, by="key", all.x=TRUE)
	trial$variety <- ifelse(is.na(trial$variety), trial$original_name, trial$variety)
	trial$original_name <- trial$key <- NULL
	trial <- trial[!is.na(trial$variety), ]
	trial <- trial[!duplicated(trial[, c("country", "farm", "variety")]), ]

	# in India and Nepal all trials are of 2009
	i <- which(trial$country != "Bangladesh")
	trial$planting_date[i] <- sub("^[0-9]{4}", "2009", trial$planting_date[i])
	trial$transplanting_date[i] <- sub("^[0-9]{4}", "2009", trial$transplanting_date[i])
	i <- which(substr(trial$planting_date, 1, 4) != substr(trial$transplanting_date, 1, 4))
	trial$planting_date[i] <- paste0(substr(trial$transplanting_date[i], 1, 4), substr(trial$planting_date[i], 5, 10))
	age <- as.integer(as.Date(trial$transplanting_date) - as.Date(trial$planting_date))
	trial$transplanting_date[which(age < 5 | age > 100)] <- NA

	trial$plot_area[trial$country == "Bangladesh"] <- NA
	trial$plot_area[which(trial$plot_area > 10000)] <- NA

	# link by the harmonized name, without case, spaces and punctuation
	trial$vkey <- gsub("[^a-z0-9]", "", tolower(trial$variety))
	trial$variety <- NULL
	trial <- trial[!duplicated(trial[, c("country", "farm", "vkey")]), ]
	d$vkey <- gsub("[^a-z0-9]", "", tolower(d$variety))
	d <- merge(d, trial, by=c("country", "farm", "vkey"), all.x=TRUE)
	d$vkey <- NULL

	d$yield[which(d$yield == 0 & !(d$damaged | d$crop_loss %in% TRUE))] <- NA
	d$damaged <- d$crop_loss <- NULL

	farms <- data.frame(
		country = r1$COUNTRY,
		farm = r1$RESPNO,
		district = trimws(r1$DISTRICT),
		location = trimws(r1$VILLAGE),
		TYPSTRESS = r1$TYPSTRESS,
		SOILTEX = r1$SOILTEX,
		FERTLITY = r1$FERTLITY,
		LANDTYPE = r1$LANDTYPE,
		TENURE = r1$TENURE,
		irrigated = r1$FIELDTYP == 1
	)
	d <- merge(d, farms, by=c("country", "farm"), all.x=TRUE)

	flood <- aggregate(list(flood = r3$FLDOCC == 1), list(country = r3$COUNTRY, farm = r3$RESPNO), any, na.rm=TRUE)
	d <- merge(d, flood, by=c("country", "farm"), all.x=TRUE)

	methods <- data.frame(ESTMETH = 1:2, planting_method = c("transplanting", "direct seeding"))
	d <- merge(d, methods, by="ESTMETH", all.x=TRUE)
	d$transplanting_date[which(d$planting_method == "direct seeding")] <- NA

	stress <- data.frame(TYPSTRESS = 1:3, stress = c("flood", "soil salinity", "other"))
	d <- merge(d, stress, by="TYPSTRESS", all.x=TRUE)
	d$stress[which(d$TYPSTRESS == 3 & d$country == "Bangladesh")] <- "drought"

	soil <- data.frame(
		SOILTEX = 1:19,
		soil_type = c("loamy", "sandy", "sandy-loamy", "clay", "clay-loam", "loamy-sand", "saline/alkaline",
			"sandy;clay", "sandy-loamy;saline/alkaline", "sandy;sandy-loamy;clay", "loamy;sandy-loamy;clay",
			"sandy;sandy-loamy", "clay;saline/alkaline", "clay-loam;saline/alkaline", "sandy loam;clay loam",
			"loamy;clay-loam", "loamy;sandy-loam", "clay;clay-loam", "sandy-loam;clay"),
		soil_texture = c("loam", "sand", "sandy loam", "clay", "clay loam", "loamy sand", NA, NA, "sandy loam", NA, NA,
			NA, "clay", "clay loam", NA, NA, NA, NA, NA)
	)
	d <- merge(d, soil, by="SOILTEX", all.x=TRUE)

	fertility <- data.frame(FERTLITY = 1:3, soil_quality = c("very fertile", "fertile", "infertile"))
	d <- merge(d, fertility, by="FERTLITY", all.x=TRUE)

	tenure <- data.frame(TENURE = 1:3, land_tenure = c("owned", "not owned", "owned;not owned"))
	d <- merge(d, tenure, by="TENURE", all.x=TRUE)

	land <- data.frame(LANDTYPE = 1:7, landscape_position = c("lowland", "midland", "upland", "lowland;midland",
		"lowland;midland;upland", "lowland;upland", "midland;upland"))
	d <- merge(d, land, by="LANDTYPE", all.x=TRUE)
	d$ESTMETH <- d$TYPSTRESS <- d$SOILTEX <- d$FERTLITY <- d$TENURE <- d$LANDTYPE <- NULL

	# centroids of districts; geo_uncertainty is the largest distance to the border
	geo <- data.frame(
		country = c("Bangladesh", "Bangladesh", "Bangladesh", "Bangladesh", "Bangladesh", "Bangladesh", "Bangladesh", "Bangladesh",
			"India", "India", "India", "India", "India", "India", "India", "India", "India", "India", "India", "India", "India", "India",
			"India", "India", "India", "India", "India", "India", "India", "India", "India", "India", "India", "Nepal", "Nepal", "Nepal",
			"Nepal", "Nepal", "Nepal"),
		district = c("Chaipainaw", "Chapainawa", "Khulna", "Mymensingh", "Naogoan", "Rajshahi", "Satkhira", "Sherpur", "24th South Parganas", "Baleswar", "Ballia", "Bhadrak", "Bhojpur", "Darbhanga", "Faizabad", "Golaghat", "Hooghly", "Howrah", "Jagalsinghpur",
			"Jajpur", "Jehanabad", "Kendrapada", "Madhugani", "Mau", "Muzaffarpur", "Nawada", "Patna", "Poligang", "Puri", "Samastipur",
			"Sibsagar", "Unnao", "Vaishali", "Banke", "Dhanusha", "Mahotari", "Rautahat", "Saptari", "Sunsari"),
		adm1 = c("Rajshahi", "Rajshahi", "Khulna", "Mymensingh", "Rajshahi", "Rajshahi", "Khulna", "Mymensingh", "West Bengal", "Odisha",
			"Uttar Pradesh", "Odisha", "Bihar", "Bihar", "Uttar Pradesh", "Assam", "West Bengal", "West Bengal", "Odisha", "Odisha", "Bihar",
			"Odisha", "Bihar", "Uttar Pradesh", "Bihar", "Bihar", "Bihar", "Bihar", "Odisha", "Bihar", "Assam", "Uttar Pradesh", "Bihar",
			"Mid-Western", "Central", "Central", "Central", "East", "East"),
		adm2 = c("Nawabganj", "Nawabganj", "Khulna", "Mymensingh", "Naogaon", "Rajshahi", "Satkhira", "Sherpur", "South 24 Parganas",
			"Baleshwar", "Ballia", "Bhadrak", "Bhojpur", "Darbhanga", "Faizabad", "Golaghat", "Hugli", "Haora", "Jagatsinghapur", "Jajapur",
			"Jehanabad", "Kendrapara", "Madhubani", "Mau", "Muzaffarpur", "Nawada", "Patna", "Patna", "Puri", "Samastipur", "Sivasagar",
			"Unnao", "Vaishali", "Bheri", "Janakpur", "Janakpur", "Narayani", "Sagarmatha", "Koshi"),
		adm3 = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
			NA, NA, NA, "Banke", "Dhanusa", "Mahottari", "Rautahat", "Saptari", "Sunsari"),
		longitude = c(88.2609, 88.2609, 89.3318, 90.4163, 88.7383, 88.5976, 89.1384, 90.0953, 88.3888, 86.8604, 84.1183, 86.5933,
			84.5565, 86.0257, 82.1033, 94.0115, 88.0126, 88.0339, 86.3189, 86.1159, 85.0221, 86.5247, 86.2171, 83.4367, 85.327, 85.517,
			85.1856, 85.1856, 85.6269, 86.001, 94.8054, 80.6063, 85.3912, 81.7748, 86.0381, 85.7994, 85.2853, 86.752, 87.1433),
		latitude = c(24.6915, 24.6915, 22.5016, 24.7221, 24.8732, 24.4152, 22.4745, 25.0921, 22.176, 21.5142, 25.8788, 20.9785, 25.454,
			26.1571, 26.6251, 26.3744, 22.9101, 22.4989, 20.1851, 20.8664, 25.1531, 20.5429, 26.3573, 26.0439, 26.147, 24.818, 25.4672,
			25.4672, 19.8253, 25.7795, 26.9991, 26.5781, 25.7474, 28.0956, 26.851, 26.8843, 26.989, 26.6069, 26.6419),
		geo_uncertainty = c(35000, 35000, 89000, 57000, 52000, 43000, 92000, 27000, 77000, 67000, 54000, 48000, 40000, 46000, 45000,
			79000, 58000, 37000, 43000, 53000, 23000, 64000, 51000, 40000, 47000, 54000, 89000, 89000, 79000, 57000, 58000, 69000, 41000,
			44000, 36000, 32000, 30000, 30000, 31000)
	)
	d <- merge(d, geo, by=c("country", "district"), all.x=TRUE)
	d$district <- NULL
	d$geo_from_source <- FALSE
	d$geo_source <- ifelse(is.na(d$latitude), NA, "GADM 4.1")

	d$trial_id <- paste(d$country, d$farm, sep="_")
	d$farm <- NULL
	d$season <- "wet"
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)

	long <- rbind(
		data.frame(record_id=d$record_id, rank_variable="preference (men)", rank_score=d$rank_men),
		data.frame(record_id=d$record_id, rank_variable="preference (women)", rank_score=d$rank_women)
	)
	long <- long[!is.na(long$rank_score), ]
	d$rank_men <- d$rank_women <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
