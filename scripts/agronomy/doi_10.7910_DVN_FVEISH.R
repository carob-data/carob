# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"AfricaRISING- Sustainable Intensification of Maize-Legume-Livestock Integrated Farming Systems in East and Southern Africa

The datasets contain field level trial data on low-input agriculture systems in Zambia

Sustainable intensification of mixed crop-livestock systems is a key pathway towards better food security, improved livelihoods, and a healthy environment. As part of the US government’s Feed the Future initiative to address hunger and food security issues in sub-Saharan Africa, the US Agency for International Development (USAID) is supporting three multi-stakeholder agricultural research projects to sustainably intensify key African farming systems. In East and Southern Africa, the project is being implemented in Tanzania and Malawi, and Zambia. In Tanzania, the project is being implemented in Babati and Kongwa districts in Manyara region of northern Tanzania and Kiteto district in Dodoma region, central Tanzania. The action sites were selected to acknowledge agro-ecological differences, allow appropriate targeting of technologies and strategies, and complement the development efforts of another USAID-supported program, the Tanzania Staples Value Chain (NAFAKA) project. In Malawi, the project is being implemented in Ntechu and Dedza districts in central Malawi where maize-based productions systems are dominant. Agroecological considerations guided the identification of research action sites. The pilot site for the study will be Eastern and Lusaka Provinces in Zambia."

issues <- "
	File 004 (gliricidia on-farm) does not specify the mineral fertilizer rate; 165:200 kg/ha (from file 001) was assumed.
	Many small villages could not be located individually and were assigned Chipata or Lundazi district centroids.
"

notes <- "
	Seven 2015/2016 AfricaRISING trials in Eastern Province, Zambia (files 001-007); Year is harvest year so planting_date is Year-1.
	Basal fertilizer is compound D (10:20:10 N:P2O5:K2O) and topdressing is urea (46% N).
	File 007 subtreat 1 (blank fertilizer rate paired against subtreat 2 at 100:100) is coded as unfertilized control (0 kg/ha).
	File 006 rows with both Grainyield and Biomassyield missing (279 rows) were dropped; Village = '0' (Chipata) and NA (Lundazi) were mapped to district centroids.
	Biomass yields lack fresh/dry specification and are stored as y_residue.
	Missing: yield_moisture.
	NOT PROCESSED
	008_arzamcimmytmanureapplonfarm2016.xlsx: crop species is not stated anywhere in the file or metadata.
"

	uri <- "doi:10.7910/DVN/FVEISH"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		project = "AfricaRISING",
		publication = NA,
		data_organization = "CIMMYT;ZARI;GT;CRS",
		data_type = "experiment",
		treatment_vars = "intercrops;land_prep_method;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield;y_residue",
		carob_contributor = "Siyabusa Mkuhlani",
		carob_effort = NA,
		carob_date = "2024-07-23"
	)

	f1 <- ff[basename(ff) == "001_arzamcimmytcamotheronfarm2016.xlsx"]
	f2 <- ff[basename(ff) == "002_arzamcimmytdoubleduponfarm2016.xlsx"]
	f3 <- ff[basename(ff) == "003_arzamcimmytexpandedsteponstation2016.xlsx"]
	f4 <- ff[basename(ff) == "004_arzamcimmytgliricidiaonfarm2016.xlsx"]
	f5 <- ff[basename(ff) == "005_arzamcimmytgliricidiaonstation2016.xlsx"]
	f6 <- ff[basename(ff) == "006_arzamcimmytgmcconfarm2016.xlsx"]
	f7 <- ff[basename(ff) == "007_arzamcimmytgmcconstation2016.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Data")
	r2 <- carobiner::read.excel(f2, sheet="data")
	r3 <- carobiner::read.excel(f3, sheet="Data")
	r4 <- carobiner::read.excel(f4, sheet="data")
	r5 <- carobiner::read.excel(f5, sheet="Data")
	r6 <- carobiner::read.excel(f6, sheet="Data")
	r7 <- carobiner::read.excel(f7, sheet="Data")

	# 1. CA mother on-farm trial (001)
	# DS = dibble stick, ATDS = animal traction direct seeding, RI = ripper, CP = conventional ploughing
	f1_split <- do.call(rbind, strsplit(as.character(r1$Fertilizerrate), ":"))
	b1 <- as.numeric(f1_split[, 1])
	t1 <- as.numeric(f1_split[, 2])
	desc1 <- tolower(trimws(r1$Description))
	crop1 <- tolower(trimws(r1$Cropgrown))
	crop1[crop1 == "soyabean"] <- "soybean"

	d1 <- data.frame(
		trial_id = paste0("001_", r1$SiteName, "_", r1$Farmerno),
		planting_date = as.character(r1$Year - 1),
		harvest_date = as.character(r1$Year),
		country = r1$Country,
		adm1 = "Eastern",
		adm2 = r1$District,
		location = r1$Camp,
		rep = as.integer(r1$Rep),
		crop = crop1,
		treatment = ifelse(desc1 == "cp sole", "Conventional ploughing sole",
			ifelse(desc1 == "ds sole", "Dibble stick sole",
			ifelse(desc1 == "ds inter", "Dibble stick intercrop",
			ifelse(desc1 == "ds rot", "Dibble stick rotation",
			ifelse(desc1 == "ri sole", "Ripper sole",
			ifelse(desc1 == "ri rot", "Ripper rotation",
			ifelse(desc1 == "atds sole", "Animal traction direct seeding sole", "Animal traction direct seeding rotation"))))))),
		land_prep_method = ifelse(desc1 == "cp sole", "conventional",
			ifelse(grepl("^ri ", desc1), "ripping", "reduced tillage")),
		planting_method = ifelse(grepl("^atds ", desc1), "mechanized", "manual"),
		intercrops = ifelse(desc1 == "ds inter", ifelse(crop1 == "maize", "cowpea", "maize"), "none"),
		crop_rotation = ifelse(desc1 == "ds rot", "maize;cowpea",
			ifelse(desc1 %in% c("atds rot", "ri rot"), "maize;soybean", "none")),
		fertilizer_type = ifelse(t1 > 0, "D-compound; urea", "D-compound"),
		N_fertilizer = 0.1 * b1 + 0.46 * t1,
		P_fertilizer = 0.2 * b1 * 0.436,
		K_fertilizer = 0.1 * b1 * 0.83,
		y_residue = r1$Biomassyield,
		yield = r1$Grainyield,
		on_farm = TRUE
	)

	# 2. Doubled-up legume on-farm trial (002)
	crop2 <- tolower(trimws(r2$Crop))
	crop2[crop2 == "groundnuts"] <- "groundnut"
	crop2[crop2 == "pigeonpea"] <- "pigeon pea"
	b2 <- as.numeric(r2$Fertrate)

	d2 <- data.frame(
		trial_id = paste0("002_", r2$Site, "_", r2$No),
		planting_date = as.character(r2$year - 1),
		harvest_date = as.character(r2$year),
		country = r2$Country,
		adm1 = "Eastern",
		adm2 = r2$District,
		location = r2$Site,
		rep = as.integer(r2$Rep),
		crop = crop2,
		treatment = paste(r2$Treat, r2$Intercropstrat, r2$Population),
		land_prep_method = ifelse(r2$Treat == "CA", "reduced tillage", "conventional"),
		planting_method = "manual",
		intercrops = ifelse(tolower(r2$Intercropstrat) == "sole", "none",
			ifelse(crop2 == "groundnut", "pigeon pea", "groundnut")),
		fertilizer_type = "D-compound",
		N_fertilizer = 0.1 * b2,
		P_fertilizer = 0.2 * b2 * 0.436,
		K_fertilizer = 0.1 * b2 * 0.83,
		y_residue = r2$Biomassyield,
		yield = r2$Grainyield,
		on_farm = TRUE
	)

	# 3. Expanded step on-station trial (003)
	f3_split <- do.call(rbind, strsplit(as.character(r3$Fertilizerrate), ":"))
	b3 <- as.numeric(f3_split[, 1])
	t3 <- as.numeric(f3_split[, 2])

	d3 <- data.frame(
		trial_id = paste0("003_", r3$Location, "_", r3$No),
		planting_date = as.character(r3$Year - 1),
		harvest_date = as.character(r3$Year),
		country = r3$Country,
		adm1 = "Eastern",
		adm2 = r3$District,
		location = r3$Location,
		rep = as.integer(r3$Rep),
		crop = tolower(trimws(r3$Crop)),
		treatment = paste(r3$Croppingstrat, r3$Residuemgm),
		land_prep_method = ifelse(r3$Residuemgm == "residues", "reduced tillage", "conventional"),
		planting_method = "manual",
		intercrops = "none",
		crop_rotation = ifelse(r3$Croppingstrat == "rotation", "maize;cowpea", "none"),
		residue_prevcrop_used = r3$Residuemgm == "residues",
		fertilizer_type = ifelse(t3 > 0, "D-compound; urea", "D-compound"),
		N_fertilizer = 0.1 * b3 + 0.46 * t3,
		P_fertilizer = 0.2 * b3 * 0.436,
		K_fertilizer = 0.1 * b3 * 0.83,
		y_residue = r3$Biomassyield + r3$Coreyield,
		yield = r3$Grainyield,
		on_farm = FALSE
	)

	# 4. Gliricidia on-farm trial (004)
	# Mineral fertilizer rate not stated in file 004; 165 kg/ha D-compound + 200 kg/ha urea assumed from file 001
	is_fert4 <- r4$fertstrat == "mineral fert"

	d4 <- data.frame(
		trial_id = paste0("004_", ifelse(is.na(r4$Village), r4$Districts, r4$Village), "_", r4$Farmerno),
		planting_date = as.character(r4$Year - 1),
		harvest_date = as.character(r4$Year),
		country = r4$Country,
		adm1 = "Eastern",
		adm2 = r4$Districts,
		location = r4$Village,
		rep = as.integer(r4$plotrep),
		crop = tolower(trimws(r4$Crop)),
		treatment = paste(r4$cropstrat, r4$fertstrat, sep="; "),
		land_prep_method = "conventional",
		planting_method = "manual",
		intercrops = ifelse(r4$cropstrat == "Gliricidia intercrop", "gliricidia", "none"),
		fertilizer_type = ifelse(is_fert4, "D-compound; urea", "none"),
		N_fertilizer = ifelse(is_fert4, 0.1 * 165 + 0.46 * 200, 0),
		P_fertilizer = ifelse(is_fert4, 0.2 * 165 * 0.436, 0),
		K_fertilizer = ifelse(is_fert4, 0.1 * 165 * 0.83, 0),
		yield = r4$Grainyield,
		on_farm = TRUE
	)

	# 5. Gliricidia on-station trial (005)
	f5_split <- do.call(rbind, strsplit(as.character(r5$fertrate), ":"))
	b5 <- as.numeric(f5_split[, 1])
	t5 <- as.numeric(f5_split[, 2])

	d5 <- data.frame(
		trial_id = paste0("005_", r5$Location, "_", r5$No),
		planting_date = as.character(r5$Year - 1),
		harvest_date = as.character(r5$Year),
		country = r5$Country,
		adm1 = "Eastern",
		adm2 = r5$District,
		location = r5$Location,
		rep = as.integer(r5$Rep),
		crop = tolower(trimws(r5$Crop)),
		treatment = paste(ifelse(is.na(r5$Intercrop), "sole maize", paste("gliricidia", r5$Intercropstrategy)), r5$fertrate),
		planting_method = "manual",
		intercrops = ifelse(is.na(r5$Intercrop), "none", tolower(trimws(r5$Intercrop))),
		fertilizer_type = "D-compound; urea",
		N_fertilizer = 0.1 * b5 + 0.46 * t5,
		P_fertilizer = 0.2 * b5 * 0.436,
		K_fertilizer = 0.1 * b5 * 0.83,
		yield = r5$grainyield,
		on_farm = FALSE
	)

	# 6. Green manure cover crops on-farm trial (006)
	# Drop 279 rows where both Grainyield and Biomassyield are NA
	r6 <- r6[!(is.na(r6$Grainyield) & is.na(r6$Biomassyield)), ]
	f6_split <- do.call(rbind, strsplit(as.character(r6$Fertilizationrate), ":"))
	b6 <- as.numeric(f6_split[, 1])
	t6 <- as.numeric(f6_split[, 2])
	crop6 <- tolower(trimws(r6$Crop))
	crop6[is.na(crop6) & r6$Subtreat == "Groundnuts"] <- "groundnut"
	crop6[crop6 == "groundnuts"] <- "groundnut"
	crop6[crop6 == "pigeonpea"] <- "pigeon pea"
	st6 <- tolower(trimws(r6$Subtreat))
	ic6 <- ifelse(st6 %in% c("mz", "groundnuts"), "none",
		ifelse(st6 == "mz-pp", ifelse(crop6 == "maize", "pigeon pea", "maize"),
		ifelse(st6 == "mz-ll", ifelse(crop6 == "maize", "lablab", "maize"),
		ifelse(crop6 == "maize", "pigeon pea;cowpea",
		ifelse(crop6 == "cowpea", "maize;pigeon pea",
		ifelse(crop6 == "pigeon pea", "maize;cowpea", "maize"))))))
	loc6 <- as.character(r6$Village)
	loc6[loc6 == "0"] <- NA_character_

	d6 <- data.frame(
		trial_id = paste0("006_", ifelse(is.na(loc6), r6$District, loc6), "_", r6$Farmerno),
		planting_date = as.character(r6$Year - 1),
		harvest_date = as.character(r6$Year),
		country = r6$Country,
		adm1 = "Eastern",
		adm2 = r6$District,
		location = loc6,
		rep = as.integer(r6$Rep),
		crop = crop6,
		treatment = paste0("T", r6$Treat, "_", r6$Subtreat),
		intercrops = ic6,
		fertilizer_type = "D-compound; urea",
		N_fertilizer = 0.1 * b6 + 0.46 * t6,
		P_fertilizer = 0.2 * b6 * 0.436,
		K_fertilizer = 0.1 * b6 * 0.83,
		y_residue = r6$Biomassyield,
		yield = r6$Grainyield,
		on_farm = TRUE
	)

	# 7. Green manure cover crops on-station trial (007)
	# subtreat 1 has blank Fertilizerrate/Ferttype paired against subtreat 2 (100:100) -> unfertilized control (0)
	is_fert7 <- !is.na(r7$Fertilizerrate)
	b7 <- ifelse(is_fert7, 100, 0)
	t7 <- ifelse(is_fert7, 100, 0)
	ic7 <- ifelse(r7$croppingstrategy == "sole", "none", tolower(trimws(r7$`Companion crop`)))
	ic7[ic7 == "pigeonpea"] <- "pigeon pea"

	d7 <- data.frame(
		trial_id = paste0("007_", r7$Location, "_", r7$No),
		planting_date = as.character(r7$Year - 1),
		harvest_date = as.character(r7$Year),
		country = r7$Country,
		adm1 = "Eastern",
		adm2 = r7$District,
		location = r7$Location,
		rep = as.integer(r7$Rep),
		crop = tolower(trimws(r7$Crop)),
		treatment = paste0("T", r7$Treat, "_sub", r7$subtreat, "_", r7$croppingstrategy),
		intercrops = ic7,
		fertilizer_type = ifelse(is_fert7, "D-compound; urea", "none"),
		N_fertilizer = 0.1 * b7 + 0.46 * t7,
		P_fertilizer = 0.2 * b7 * 0.436,
		K_fertilizer = 0.1 * b7 * 0.83,
		y_residue = ifelse(is.na(r7$Coreyield), r7$Biomassyield, r7$Biomassyield + r7$Coreyield),
		yield = r7$Grainyield,
		on_farm = FALSE
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7)
	d$location <- carobiner::fix_name(d$location, "title")

	# Georeferencing: known places plus Chipata/Lundazi district centroids for unlocated villages
	pts <- data.frame(
		location = c(
			"Chanje", "Hoya", "Kapara", "Kawalala", "Mtaya", "Vuu", "Msekera Research Station", "Msekera",
			"Chilikumtima Farm", "Chindimba", "Kajuuluke Farm", "Tyson Farm", "Chikata", "Itaye", "Jabesi",
			"Langa", "Mapili", "Malaya", "Mduwa", "Ngapu", "Mizeck", "Masaiti Farm", "Kamukwezi School",
			"Mukaya", "Musalemela Farm", "Mwase Farm", "Wasogoza Farm", "Chimpapi", "Julius", "Mlaka",
			"Katambala", "Musonepo", "Chigona", "Kafwadala", "Magoda", "Mapato", "Chuma", "Chikungu Farm",
			"Kalimba", "Kafwanda", "Vyalaviandu", "Kamtemeni", "Kwaule", "Mtavu", "Fobo", "Luambwa",
			"Kajepu", "Kanyondo", "Mahobe", "Holoholo", "Chikungu Farms", "Kafyanda"
		),
		longitude = c(
			32.8513, 33.174511, 32.52324, 31.80801, 32.65, 33.2333, 32.6447, 32.52431,
			33.1782, 31.1333333, 32.74398, 32.74398, 32.6447001, 32.6447001, 32.6447001,
			31.93333, 32.6447001, 32.6447001, 32.6447001, 32.6447001, 32.6447001, 33.1745097, 33.1745097,
			33.1745097, 33.1745097, 32.91667, 33.1745097, 33.1745097, 33.1745097, 32.743987,
			32.3, 32.743987, 33.2833, 33.1745097, 32.6447001, 32.65, 32.65, 31.63333,
			32.18333, 33.1782, 33.1782, 32.6447001, 32.7439873, 33.45, 33.1745097, 33.18594,
			33.1745097, 33.1745097, 33.1745097, 33.1745097, 31.63333, 33.1782
		),
		latitude = c(
			-13.3874, -12.284898, -13.51473, -14.19957, -14.01667, -12.3333, -13.64451, -13.6407,
			-12.29292, -13.65, -12.53213, -12.53213, -13.6445104, -13.6445104, -13.6445104,
			-14.31667, -13.6445104, -13.6445104, -13.6445104, -13.6445104, -13.6445104, -12.2848978, -12.2848978,
			-12.2848978, -12.2848978, -13.01667, -12.2848978, -12.2848978, -12.2848978, -12.532131,
			-11.1666667, -12.532131, -12.4, -12.2848978, -13.6445104, -13.63333, -13.63333, -14.53333,
			-13.23333, -12.29292, -12.29292, -13.6445104, -12.532131, -12.417, -12.2848978, -11.831,
			-12.2848978, -12.2848978, -12.2848978, -12.2848978, -14.53333, -12.29292
		),
		geo_from_source = FALSE
	)
	d <- merge(d, pts, by="location", all.x=TRUE)
	# District centroids for rows where Village was NA (Lundazi) or "0" (Chipata)
	i_ch <- is.na(d$longitude) & d$adm2 == "Chipata"
	d$longitude[i_ch] <- 32.6447
	d$latitude[i_ch] <- -13.6445
	d$geo_from_source[i_ch] <- FALSE
	i_lu <- is.na(d$longitude) & d$adm2 == "Lundazi"
	d$longitude[i_lu] <- 33.1745
	d$latitude[i_lu] <- -12.2849
	d$geo_from_source[i_lu] <- FALSE

	d$yield_part <- ifelse(d$crop %in% c("groundnut", "pigeon pea", "soybean", "cowpea", "common bean", "lablab"), "seed", "grain")
	d$yield_isfresh <- NA
	d$is_survey <- FALSE
	d$irrigated <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


