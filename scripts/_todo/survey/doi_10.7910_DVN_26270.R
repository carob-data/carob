# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_size_class: size class that was used to sample the households (marginal, small, medium, large)
# bunded: is the (upland) plot surrounded by bunds?
# seeding_method: "dry" or "wet" direct seeding

## NEW VALUES
# insecticide_product: phosphamidon

carob_script <- function(path) {

"
Socio-economic dynamics of rice production system in inland areas of Orissa

The objectives of the project are: (1) to analyze the spatial patterns of rice productivity growth in the context of broader changes taking place in agriculture; (2) to analyze the patterns of rice technology adoption, constraints to adoption and importance of rice in rural livelihoods; and (3) to draw implications for technology design and policy reforms needed to accelerate rice productivity growth.
"

issues <- "
	Variety code 1061 is Bhajana in the code description, but Mugai in the input data. Mugai was used.
	The weight of a cartload of manure is not given; 300 kg was used, from the code description of doi:10.7910/DVN/26233.
	Masinakati is in Betonati block and Tulasichaura in Suliapada block in the code description, but the reverse on maps.
	Grommer is 10-26-26 in the code description, but 28-28-0 in that of doi:10.7910/DVN/26233.
"

notes <- "
	IRRI and OUAT survey of 200 households in four villages, stratified by farm size, in 1999 and 2000.
	One record for each year, season, plot and crop (Landuse.XLS). The same households, and mostly the same plots, are in both years.
	Removed: 36 fallow plots without a crop, 2 plots that were not transplanted, and perennials without a harvest (16 bamboo and 4 sabai grass).
	yield = production / area, as reported by the farmers. Production was in quintals of 100 kg.
	Crops that were lost to a reported cause (drought, flood) have a yield of 0. Other zero harvests are NA.
	Rice yields above 0 but below 100 kg/ha are NA.
	The survey year is used as planting date; there are no data on planting or harvest dates.
	Inputs and labour of rice were asked for selected plots, or for a part (such as 0.4 ha) of a plot.
	Inputs of the other crops were asked by household and crop. The rates per ha were used for all plots with that crop.
	N, P and K are computed from the products and the grades in the code description.
	Manure was in kg in Pasticudi and in cartloads in the other villages.
	Labour is in person-days; children are counted as adults. labour_cost is for hired labour.
	Family and hired labour are not separated for the other crops: plot_labour_hh and plot_labour_hired are NA.
	land_prep_cost is for hired bullocks and tractors. equipment_cost is for hired tractors.
	percentage_sold and crop_price are by household, year and crop (Disposal.XLS).
	Household data are for the head, in the same year. Active ingredients are from the code description.
	Coordinates are centroids of village polygons. For Masinakati it is the average of two villages 12 km apart.
	NOT PROCESSED: other household members, assets, income, credit, migration, by-product use, constraints, changes in crops and technology, and market access.
"

	uri <- "doi:10.7910/DVN/26270"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "Landuse.XLS"]
	f2 <- ff[basename(ff) == "Landhold.xls"]
	f3 <- ff[basename(ff) == "RiceInp.xls"]
	f4 <- ff[basename(ff) == "NonRiceInp.xls"]
	f5 <- ff[basename(ff) == "Demog.xls"]
	f6 <- ff[basename(ff) == "Disposal.XLS"]

	# land use, parcels and farms
	r1 <- carobiner::read.excel(f1, sheet="LandUse", skip=7, col_types="text")
	r2 <- carobiner::read.excel(f2, sheet="LandDescrip", skip=5, guess_max=10000)
	r3 <- carobiner::read.excel(f2, sheet="Landhold", skip=7, guess_max=10000)
	# material inputs and labour. The names of repeated columns get the column number
	r4 <- as.data.frame(carobiner::read.excel(f3, sheet="Material", skip=5, guess_max=10000))
	r5 <- as.data.frame(carobiner::read.excel(f3, sheet="Labor", skip=6, guess_max=10000))
	r6 <- as.data.frame(carobiner::read.excel(f4, sheet="Material", skip=5, col_types="text"))
	r7 <- as.data.frame(carobiner::read.excel(f4, sheet="Labor", skip=6, guess_max=10000))
	# households and sales
	r8 <- carobiner::read.excel(f5, sheet="HHInfo", skip=6, col_types="text")
	r9 <- carobiner::read.excel(f6, sheet="Disposal", skip=6, col_types="text")

	## codes
	crops <- data.frame(
		code = as.character(1:23),
		crop = c("rice", "mung bean", "horse gram", "vegetable", "wheat", "chickpea", "grass pea", "cotton", "black gram", "pigeon pea", "sugarcane", "groundnut", "sabai grass", "bamboo", "onion",
			"finger millet", "pea", "castor bean", "mustard", "chili pepper", "vegetable", "eggplant", "sesame"),
		yield_part = c("grain", "seed", "seed", NA, "grain", "seed", "seed", "bolls", "seed", "seed", "stems", "pod", "aboveground biomass", "stems", "bulbs",
			"grain", "seed", "seed", "seed", "fruit", NA, "fruit", "seed")
	)
	mv <- c("Swarna", "Parijat", "Hira", "Lalat", "Rudra", "Culture-1", "Jhau", "Utkal Prava", "Pathara", "Khandagiri", "No.51", "Sarada", "Moti", "Annapurna", "Gitanjali", "Mugai", "Patharasala", "CR 1030", "Kalinga")
	tv <- c("Chetka", "Mugudhi", "Gurian", "Sarian", "Mahipal", "Kusuma", "Karni", "Badamahipal", "Assamchudi", "Burei", "Malpatri", "Biramani", "Locha", "Sela", "Gelei", "Jabda", "Jangalijata", "Jatakalam", "Burian", "Jhari", "Kankani", "Selaburi", "Puagi", "Hiran", "Bundei", "Kharkal", "Kainch", "Paniruhi", "Bhutia", "Asu", "Kakhuria", "Jaladhan", "Goda", "Jiramani", "Rangi", "Raishari", "Raichini", "Khakra", "Lal", "Maljhinga", "Dani", "Bhuska", "Kalia", "Karanga", "Baigan Bhija", "Nardi", "Sunga", "Katamudi", "Agnisal", "Kerakhandi", "Khajur Jhumpa", "Saljhati", "Kulichor", "Jhinga", "Kalama", "Baidyaraj", "Putiashakar", "Nilamani", "Karlabhuta", "Ganjeikali", "Mugai", "Uddkurkur", "Chaina", "Harishankar", "Bidera")
	varieties <- data.frame(
		vcode = c(1:length(mv), 1000 + 1:length(tv), 1000, 2000),
		variety = c(mv, tv, NA, NA),
		variety_type = c(rep(c("improved", "traditional"), c(length(mv), length(tv))), "improved", "traditional")
	)
	products <- data.frame(
		code = c(1:6, 10),
		type = c("urea", "SSP", "DAP", "KCl", "NPK", "NP", "gypsum"),
		N = c(46, 0, 18, 0, 10, 28, 0),
		P2O5 = c(0, 16, 46, 0, 26, 28, 0),
		K2O = c(0, 0, 0, 58, 26, 0, 0)
	)
	insecticides <- c("endosulfan", "dimethoate", "phosphamidon", "oxydemeton-methyl", "endosulfan", "monocrotophos", "endosulfan", "imidacloprid", "phorate", "malathion")
	seasons <- c("early wet", "kharif", "rabi", "summer")

	## land use
	d1 <- data.frame(
		hhid = paste(r1$District, r1$Village, r1$Type, r1$Farmer, sep="-"),
		year = as.integer(r1$Year),
		parcel = as.integer(r1$Parcel),
		plot = as.integer(r1$Plot),
		field_id = paste0(r1$Parcel, "-", r1$Plot, ifelse(is.na(r1$Subplot), "", paste0("-", r1$Subplot))),
		season = seasons[as.integer(r1$Season)],
		code = r1$Crop,
		# "Asu" and "Bhutia" were not coded
		vcode = as.integer(c(Asu="1030", Bhutia="1029")[r1$Variety]),
		intercropped = r1$Cropping == "2",
		field_size = round(as.numeric(r1$Area), 4),
		planting_method = c("direct seeding", "direct seeding", "transplanting")[as.integer(r1$CEMethod)],
		seeding_method = c("dry", "wet", NA)[as.integer(r1$CEMethod)],
		prod = as.numeric(r1$Prod),
		byprod = as.numeric(r1$Byprod),
		remarks = tolower(r1$x)
	)
	i <- grepl("^[0-9]+$", r1$Variety)
	d1$vcode[i] <- as.integer(r1$Variety[i])
	d1 <- merge(d1, crops, by="code")
	d1 <- merge(d1, varieties, by="vcode", all.x=TRUE)
	d1$variety[d1$crop != "rice"] <- NA
	d1$variety_type[d1$crop != "rice"] <- NA
	d1 <- d1[!(d1$crop %in% c("bamboo", "sabai grass") & is.na(d1$prod)), ]
	d1 <- d1[!grepl("transplanting could not", d1$remarks), ]

	stress <- cbind(
		ifelse(grepl("flood", d1$remarks), "flood", NA),
		ifelse(grepl("drought|shortage of water|water shortage", d1$remarks), "drought", NA),
		ifelse(grepl("water logging", d1$remarks), "excess water", NA),
		ifelse(grepl("wind", d1$remarks), "wind", NA)
	)
	d1$stress <- apply(stress, 1, \(x) paste(x[!is.na(x)], collapse=";"))
	d1$stress[d1$stress == ""] <- NA
	# quintal is 100 kg
	d1$yield <- 100 * d1$prod / d1$field_size
	d1$fwy_residue <- 100 * d1$byprod / d1$field_size
	# a zero harvest is only used if the cause was reported
	d1$yield[d1$yield %in% 0 & !grepl("affected|damage|destroyed", d1$remarks)] <- NA
	# far too low for rice
	d1$yield[which(d1$crop == "rice" & d1$yield > 0 & d1$yield < 100)] <- NA

	## parcels
	d2 <- data.frame(
		hhid = paste(r2$District, r2$Village, r2$Type, r2$Farmer, sep="-"),
		year = r2$Year,
		parcel = r2$Parcel,
		land_type = c("upland", "upland", "medium", "lowland", "very lowland")[r2$Topog],
		bunded = c(TRUE, FALSE, NA, NA, NA)[r2$Topog],
		soil_texture = c("clay", "clay loam", "sandy clay loam", "sandy loam", "loamy sand", "loam", "sand")[r2$Soiltype],
		soil_quality = c("very good", "good", "average", "poor", "very poor")[r2$LandQlty],
		irrigated = r2$IrrigSrc != 4,
		irrigation_source = c("canal", "groundwater", "groundwater", "none", "small reservoir", "groundwater")[r2$IrrigSrc],
		land_tenure = c("owned", "sharecropped", "rented-in", "rented-out")[r2$Tenure]
	)

	## inputs for rice, for each selected plot
	id <- data.frame(
		id = paste0("r", 1:nrow(r4)),
		hhid = paste(r4$District, r4$Village, r4$Type, r4$Farmer, sep="-"),
		year = r4$Year,
		parcel = r4$Parcel,
		plot = r4$Plot,
		season = seasons[r4$Season],
		crop = "rice",
		area = r4$Area
	)
	z <- r4
	i <- sapply(z, is.numeric)
	z[i][is.na(z[i])] <- 0
	fert <- lapply(1:4, \(i) data.frame(id=id$id, area=id$area, code=z[[paste0("Fert", i, "Type")]], amount=z[[paste0("Fert", i, "Qty")]],
		cost=z[[c("Fert2Cost...24", "Fert2Cost...28", "Fert3Cost", "Fert4Cost")[i]]]))
	pest <- data.frame(id=id$id, area=id$area, code=z$Ins1Type, cost=z$Ins1Cost)
	d3 <- data.frame(id,
		seed_rate = z$SeedQty / id$area,
		seed_cost = z$SeedCost / id$area,
		# manure is in kg in the second village (Pasticudi), and in cartloads (of 300 kg) in the others
		OM_amount = z$FYMQUA * ifelse(z$Village == 2, 1, 300) / id$area,
		OM_cost = z$FYMCOST / id$area,
		land_prep_cost = z$HireBullCost / id$area,
		equipment_cost = 0,
		land_prep_traction = ifelse(z$OwnBullQty + z$HireBullQty > 0, "animal", NA)
	)
	l <- r5
	names(l) <- paste0("lab.", names(l))
	names(l)[1:11] <- c("District", "year", "Village", "Type", "Farmer", "parcel", "plot", "sub", "v1", "v2", "Season")
	hh <- grep("F(M|F|Ch)$", names(l), value=TRUE)
	hired <- grep("H(M|F|Ch)$", names(l), value=TRUE)
	costs <- grep("LCost$", names(l), value=TRUE)
	i <- c(hh, hired, costs)
	l[i][is.na(l[i])] <- 0
	labour <- data.frame(
		hhid = paste(l$District, l$Village, l$Type, l$Farmer, sep="-"),
		year = l$year,
		parcel = l$parcel,
		plot = l$plot,
		season = seasons[l$Season],
		labour_hh = rowSums(l[hh]) / l$lab.Area,
		labour_hired = rowSums(l[hired]) / l$lab.Area,
		labour_cost = rowSums(l[costs]) / l$lab.Area,
		weeding_labour = rowSums(l[grep("^lab.HW[FH](M|F|Ch)$", names(l))]) / l$lab.Area,
		weeding_labour_cost = l$lab.HWLCost / l$lab.Area,
		fertilizer_labour = rowSums(l[grep("^lab.Fert[FH](M|F|Ch)$", names(l))]) / l$lab.Area
	)
	d3 <- merge(d3, labour, by=c("hhid", "year", "parcel", "plot", "season"), all.x=TRUE)
	d3$labour <- d3$labour_hh + d3$labour_hired

	## inputs for the other crops, for each household and crop
	r6 <- r6[!is.na(r6$Crop), ]
	r7 <- r7[!is.na(r7$Crop), ]
	r6$Fert1Type[r6$Fert1Type %in% "Gypsum"] <- "10"
	z <- data.frame(lapply(r6[-c(10, 53)], as.numeric))
	z[is.na(z)] <- 0
	id <- data.frame(
		id = paste0("n", 1:nrow(z)),
		hhid = paste(z$District, z$Village, z$Type, z$Farmer, sep="-"),
		year = z$Year,
		season = seasons[z$Season],
		crop = crops$crop[z$Crop],
		area = z$Area...9
	)
	fert <- c(fert, lapply(1:4, \(i) data.frame(id=id$id, area=id$area, code=z[[paste0("Fert", i, "Type")]], amount=z[[paste0("Fert", i, "Qty")]], cost=z[[paste0("Fert", i, "Cost")]])))
	pest <- rbind(pest, do.call(rbind, lapply(1:3, \(i) data.frame(id=id$id, area=id$area, code=z[[paste0("Ins", i, "Type")]], cost=z[[paste0("Ins", i, "Cost")]]))))
	d4 <- data.frame(id,
		seed_rate = z$Seed / id$area,
		seed_cost = z$SeedCost / id$area,
		OM_amount = z$FYMQT * ifelse(z$Village == 2, 1, 300) / id$area,
		OM_cost = z$FYMCOST / id$area,
		land_prep_cost = (z$TractCost + z$BullCost) / id$area,
		equipment_cost = z$TractCost / id$area,
		land_prep_traction = c(NA, "tractor", "animal", "tractor;animal")[1 + (z$TractQty > 0) + 2 * (z$BullQty > 0)]
	)
	# amounts of groundnut seed below 1 kg/ha are not possible, the unit is not clear
	d4$seed_rate[d4$crop == "groundnut" & d4$seed_rate < 10] <- NA
	l <- r7
	work <- grep("(Male|Fem|Ch)(\\.\\.\\.[0-9]+)?$", names(l), value=TRUE)
	costs <- grep("Cost(\\.\\.\\.[0-9]+)?$", names(l), value=TRUE)
	i <- c(work, costs)
	l[i][is.na(l[i])] <- 0
	labour <- data.frame(
		hhid = paste(l$District, l$Village, l$Type, l$Farmer, sep="-"),
		year = l$Year,
		season = seasons[l$Season],
		crop = crops$crop[l$Crop],
		labour = rowSums(l[work]) / l$Area...9,
		labour_cost = rowSums(l[costs]) / l$Area...9,
		weeding_labour = (l$WeedMale + l$WeedFem + l$WeedCh) / l$Area...9,
		weeding_labour_cost = l$WeedCost / l$Area...9,
		fertilizer_labour = (l$FertMale + l$FertFem + l$FertCh) / l$Area...9
	)
	d4 <- merge(d4, labour, by=c("hhid", "year", "season", "crop"), all.x=TRUE)

	## fertilizers and insecticides, for all crops
	fert <- merge(do.call(rbind, fert), products, by="code")
	d5 <- data.frame(
		id = fert$id,
		fertilizer_amount = fert$amount / fert$area,
		fertilizer_cost = fert$cost / fert$area,
		N_fertilizer = fert$amount * fert$N / 100 / fert$area,
		P_fertilizer = fert$amount * fert$P2O5 / 100 / 2.29 / fert$area,
		K_fertilizer = fert$amount * fert$K2O / 100 / 1.2051 / fert$area
	)
	d5 <- aggregate(. ~ id, d5, sum)
	d5 <- merge(d5, aggregate(cbind(fertilizer_type=type) ~ id, fert, \(x) paste(sort(unique(x)), collapse=";")), by="id")
	pest <- pest[pest$code > 0, ]
	pest$product <- insecticides[pest$code]
	pest$cost <- pest$cost / pest$area
	pest <- merge(aggregate(cbind(insecticide_cost=cost) ~ id, pest, sum), aggregate(cbind(insecticide_product=product) ~ id, pest, \(x) paste(sort(unique(x)), collapse=";")), by="id")

	rice <- d1$crop == "rice"
	d <- carobiner::bindr(
		merge(d1[rice, ], d3, by=c("hhid", "year", "parcel", "plot", "season", "crop"), all.x=TRUE),
		merge(d1[!rice, ], d4, by=c("hhid", "year", "season", "crop"), all.x=TRUE)
	)
	d <- merge(d, d5, by="id", all.x=TRUE)
	d <- merge(d, pest, by="id", all.x=TRUE)
	d <- merge(d, d2, by=c("hhid", "year", "parcel"), all.x=TRUE)

	# plots with input data, but without fertilizer or insecticide. There are no data on herbicides because none were used
	inputs <- !is.na(d$id)
	d$fertilizer_used <- ifelse(inputs, !is.na(d$fertilizer_type), NA)
	d$insecticide_used <- ifelse(inputs, !is.na(d$insecticide_product), NA)
	d$herbicide_used <- ifelse(inputs, FALSE, NA)
	d$herbicide_product <- ifelse(inputs, "none", NA)
	d$herbicide_cost <- ifelse(inputs, 0, NA)
	d$fertilizer_type[d$fertilizer_used %in% FALSE] <- "none"
	d$insecticide_product[d$insecticide_used %in% FALSE] <- "none"
	d[d$fertilizer_used %in% FALSE, c("fertilizer_amount", "fertilizer_cost", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- 0
	d$insecticide_cost[d$insecticide_used %in% FALSE] <- 0
	d$OM_used <- d$OM_amount > 0
	d$OM_type <- c("none", "farmyard manure")[d$OM_used + 1]
	# costs were only reported if the seed or manure was bought
	d$OM_cost[d$OM_used & d$OM_cost == 0] <- NA
	d$seed_cost[d$seed_cost %in% 0] <- NA
	d$seed_rate[d$seed_rate %in% 0] <- NA
	d$plot_labour_hh <- d$labour_hh * d$field_size
	d$plot_labour_hired <- d$labour_hired * d$field_size

	## households
	d6 <- data.frame(
		hhid = paste(r8$District, r8$Village, r8$Type, r8$Farmer, sep="-"),
		year = as.integer(r8$Year),
		member = r8$Member,
		age = as.numeric(r8$Age),
		sex = c("male", "female")[as.integer(r8$Sex)],
		education_years = as.numeric(r8$SchoolYrs),
		occupation = c("farming", "salaried job", "service", "private business", "student", "other", "household work and farming", "rope making", "farm and non-farm labour")[as.integer(r8$Occup1)]
	)
	members <- aggregate(cbind(hh_size=member) ~ hhid + year, d6, length)
	d6 <- merge(d6[d6$member == "1", names(d6) != "member"], members, by=c("hhid", "year"))
	leasedout <- ifelse(is.na(r3$Leasout), 0, r3$Leasout)
	d7 <- data.frame(
		hhid = paste(r3$District, r3$Village, r3$Type, r3$Farmer, sep="-"),
		year = r3$Year,
		farm_size_class = c("marginal", "small", "medium", "large")[r3$Type],
		farmland_owned = r3$OwnCult + leasedout,
		farmland_rentedin = r3$LeasIn,
		farmland_rentedout = leasedout
	)

	## sales, by household and crop. Nothing was sold if the amount is not given
	sales <- data.frame(
		hhid = paste(r9$District, r9$Village, r9$Type, r9$Farmer, sep="-"),
		year = as.integer(r9$Year),
		crop = crops$crop[as.integer(r9$Crop)],
		produced = as.numeric(r9$Prod),
		sold = ifelse(is.na(r9$QtySold), 0, as.numeric(r9$QtySold)),
		price = as.numeric(r9$Price) / 100
	)
	d8 <- aggregate(cbind(produced, sold) ~ hhid + year + crop, sales, sum)
	d8$percentage_sold <- 100 * d8$sold / d8$produced
	d8 <- merge(d8, aggregate(cbind(crop_price=price) ~ hhid + year + crop, sales, mean), by=c("hhid", "year", "crop"), all.x=TRUE)
	d8$produced <- d8$sold <- NULL

	d <- merge(d, d6, by=c("hhid", "year"), all.x=TRUE)
	d <- merge(d, d7, by=c("hhid", "year"), all.x=TRUE)
	d <- merge(d, d8, by=c("hhid", "year", "crop"), all.x=TRUE)

	# village polygons in https://github.com/datta07/INDIAN-SHAPEFILES. Masinakati is the average of two villages in Suliapada block
	geo <- data.frame(
		village = c("1-1", "1-2", "2-3", "2-4"),
		adm2 = c("Kalahandi", "Kalahandi", "Mayurbhanj", "Mayurbhanj"),
		location = c("Sergad", "Pasticudi", "Masinakati", "Tulasichaura"),
		longitude = c(83.4638, 83.1796, 86.865, 86.8483),
		latitude = c(20.1666, 20.0193, 22.044, 21.7522),
		geo_uncertainty = c(1500, 1500, 7000, 1500)
	)
	d$village <- substr(d$hhid, 1, 3)
	d <- merge(d, geo, by="village", all.x=TRUE)

	d$planting_date <- as.character(d$year)
	d$survey_year <- d$year
	d$country <- "India"
	d$adm1 <- "Odisha"
	d$geo_from_source <- FALSE
	d$geo_source <- "https://github.com/datta07/INDIAN-SHAPEFILES"
	d$currency <- "INR"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE

	d$village <- d$year <- d$parcel <- d$plot <- d$id <- d$area <- d$code <- d$vcode <- d$prod <- d$byprod <- d$remarks <- d$labour_hh <- d$labour_hired <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
