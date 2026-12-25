# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_size_class: size class that was used to sample the households (marginal, small, medium, large)
# bunded: is the (upland) plot surrounded by bunds?
# seeding_method: "dry" or "wet" direct seeding
# planting_week, harvest_week: week of the month (1 to 4) of planting (or transplanting) and harvest
# residue_price: price of straw and other crop residues (currency/kg)

## NEW VALUES
# insecticide_product: phosphamidon

carob_script <- function(path) {

"
Rice Technology Adoption in Orissa

Objectives of the study are to identify rice varieties that are recently being adopted by the farmers in the past 5 years, to estimate the extent of adoption and to identify factors influencing farmers to shift to new varieties.
"

issues <- "
	The crop year is not given. It is assumed to be 2004-05, because few new varieties (9 of 561) were first grown in 2005.
	The villages Bhuintikira and Gadtiapalli were not located; their coordinates are for the Attabira block.
	Rocord (fertilizer), Furate and Super killer (insecticides) were not identified.
"

notes <- "
	IRRI and OUAT survey of rice varieties; 301 households in 12 villages in 6 districts, stratified by farm size.
	One record for each season, parcel, plot and crop (Landuse.XLS). Four fallow plots were removed.
	yield = production / area, as reported by the farmers. Production was in quintals of 100 kg.
	Six plots of rice were lost ('Damaged due to flood', no harvest): yield is 0.
	Inputs and labour (RiceInp.xls) were only asked for selected rice plots, about three for each household.
	One plot (Angul-S-15, 2-2) is twice in the input tables. The material inputs are the same, but labour differs and is NA.
	Planting and harvest were reported by month and week. For transplanted rice planting_date is the transplanting date.
	planting_date is '2004' for three kharif plots with an unlikely month (January and October).
	N, P and K are computed from the products and the grades in the code description. They are NA if Rocord was used.
	Labour is in person-days. plot_labour_hh and plot_labour_hired are for the whole plot. labour_cost is for hired labour.
	Seed and manure costs include the value of the farmer's own seed and manure, if it was reported.
	land_prep_cost is hired tractors, power tillers and bullocks, and fuel. equipment_cost is hired tractors, power tillers and threshers.
	percentage_sold is by household and crop. Active ingredients of pesticides were derived from the brand names.
	Coordinates are centroids of village polygons. The blocks are Salipur, Attabira, Puri Sadar, Ersama, Angul and Nuapada Sadar.
	NOT PROCESSED: household members other than the head (Demog), income other than crop sales (Income), pesticide amounts, hours of power use, varieties that were adopted or abandoned (RiceTech), seed replacement (SeedRep).
"

	uri <- "doi:10.7910/DVN/26233"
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
	f2 <- ff[basename(ff) == "Landhold.XLS"]
	f3 <- ff[basename(ff) == "RiceInp.xls"]
	f4 <- ff[basename(ff) == "Demog.xlsx"]
	f5 <- ff[basename(ff) == "Income.XLS"]

	# land use. The names of repeated columns get the column number
	r1 <- carobiner::read.excel(f1, sheet="LandUse", skip=7, guess_max=10000)
	# plots
	r2 <- carobiner::read.excel(f2, sheet="LandDescrip", skip=5, guess_max=10000)
	# material inputs and labour for the selected plots
	r3 <- carobiner::read.excel(f3, sheet="Material", skip=5, guess_max=10000)
	r4 <- carobiner::read.excel(f3, sheet="Labor", skip=6, guess_max=10000)
	# households
	r5 <- carobiner::read.excel(f4, sheet="Demog", skip=6, col_types="text")
	r6 <- carobiner::read.excel(f5, sheet="Crop sale", skip=6, guess_max=10000)

	## codes
	mv <- c("Swarna", "Lalat/Samrat", "Balaram", "Puja", "Durga", "Ramchandi", "Chhaakhi/Kalashree", "CR 141", "Kanchana", "CR 1018", "CR 1030", "CR 1009", "Saragatara", "CRLC 899", "T 1242", "Culture M11", "Khandagiri", "Culture M10/S10", "Moti", "CR 1014", "Sujata", "Lunishree", "CR 1021", "Culture S6", "Jagannath", "IET 5656", "Parijata", "IR36", "Basanti", "Debasis", "Tulashi", "CR 1590", "Sarala", "Gitanjali", "Saraswati", "Jagabalia", "CR 77", "Masuri", "Ambica", "Lakshyahira", "MTU 1010", "MTU 1001", "Mahamaya", "HMT", "Purnima", "Sarathi", "Annapurna", "Gangasafari", "Jajati", "Surendra", "Mahanadi", "Gajapati", "Daya", "Superstar", "Arnapurna")
	tv <- c("Saruchina", "Sebatipokhia", "Jagannath Ballabha", "Sitabhoga", "Ratanchudi", "Chandrapuri", "Madhupiri", "Bhubaniukuda", "Rajabhoga", "Kalamkathi", "Badakalamula", "Sanakalamula", "Rasapanjari", "Baunsagaja", "Machhakanta", "Sunakhala", "Budhamunda", "Bhandi", "Betanasia", "Matia", "Hajarimala", "Maurakantha", "Baula", "Kakudia", "Malabati", "Kedaragouri", "Bhanumati", "Koili", "Hiramala", "Basumati", "Pakshira", "Bankoi", "Suaaboula", "Dhalakartika", "Bangaramadhabi", "Motara", "Kakudimangi", "Kalapakhia", "Kelikadamba", "Gagabhoga", "Kalasura", "Champa", "Bachhakalama", "Bhutia", "Hanseswari", "Muktapakhia", "Chandainakhi", "Pathuria", "Sahani", "Suhabaula", "Nababi", "Masinaphula", "Jhuli", "Biramani", "Bitibaula", "Sapari", "Changuri", "Kantamali", "Bunda", "Sankari", "Khalia", "Kuadi", "Gurmati", "Jagati", "Serla", "Lachai", "Dubraj", "Yubraj", "Sukalaghata", "Jaiphula")
	varieties <- data.frame(
		crop = "rice",
		mvtv = rep(1:2, c(length(mv), length(tv))),
		variety_code = c(1:length(mv), 1:length(tv)),
		variety = c(mv, tv),
		variety_type = rep(c("improved", "traditional"), c(length(mv), length(tv)))
	)

	## plots, seasons and crops
	flood <- r1$Remarkds %in% "Damaged due to flood"
	# the second crop column should be used. It is 0 for the plots that were lost
	icrop <- ifelse(flood, r1[["Crop...8"]], r1[["Crop...9"]])
	d1 <- data.frame(
		hhid = paste(r1$District, r1$Type, r1$Farmer, sep="-"),
		parcel = r1$Parcel,
		plot = r1$Plot,
		field_id = paste(r1$Parcel, r1$Plot, sep="-"),
		season = c("kharif", "rabi")[r1$Season],
		crop = c("none", "rice", "mung bean", "black gram", "jute", "groundnut", "horse gram", "pigeon pea")[icrop + 1],
		yield_part = c("none", "grain", "seed", "seed", "stems", "pod", "seed", "seed")[icrop + 1],
		intercropped = r1$Cropping == 2,
		mvtv = r1$MVTV,
		variety_code = r1$Variety,
		field_size = r1$Area,
		planting_method = c("direct seeding", "direct seeding", "transplanting")[r1$CEMethod],
		seeding_method = c("dry", "wet", NA)[r1$CEMethod],
		plantmonth = r1$CEMon,
		planting_week = as.integer(r1$CEWk),
		harvestmonth = r1$HarvMon,
		harvest_week = as.integer(r1$HarvWk),
		# production in quintals
		yield = ifelse(flood, 0, 100 * r1[["Prod...19"]] / r1$Area),
		fwy_residue = 100 * r1[["Byprod...20"]] / r1$Area,
		production = 100 * r1[["Prod...19"]],
		crop_price = r1[["Prod...21"]],
		residue_price = r1[["Byprod...22"]],
		stress = ifelse(flood, "flood", NA)
	)
	d1 <- d1[d1$crop != "none", ]
	d1 <- merge(d1, varieties, by=c("crop", "mvtv", "variety_code"), all.x=TRUE)

	## dates
	# kharif is planted in May to September and harvested before February
	d1$plantmonth[d1$season == "kharif" & !(d1$plantmonth %in% 5:9)] <- NA
	pyear <- ifelse(d1$season == "kharif" | d1$plantmonth > 9, 2004, 2005)
	hyear <- ifelse(d1$season == "kharif" & d1$harvestmonth > 2, 2004, 2005)
	d1$planting_date <- ifelse(is.na(d1$plantmonth), as.character(ifelse(d1$season == "kharif", 2004, 2005)), sprintf("%d-%02d", as.integer(pyear), as.integer(d1$plantmonth)))
	d1$planting_week[is.na(d1$plantmonth)] <- NA
	d1$harvest_date <- ifelse(is.na(d1$harvestmonth), NA, sprintf("%d-%02d", as.integer(hyear), as.integer(d1$harvestmonth)))
	d1$transplanting_date <- ifelse(d1$planting_method %in% "transplanting", d1$planting_date, NA)

	## characteristics of the plots
	d2 <- data.frame(
		hhid = paste(r2$District, r2$Type, r2$Farmer, sep="-"),
		parcel = r2$Parcel,
		plot = r2$Plot,
		area = r2$Area,
		land_type = c("upland", "upland", "medium", "lowland", "very lowland")[r2$Topog],
		bunded = c(TRUE, FALSE, NA, NA, NA)[r2$Topog],
		soil_texture = c("clay", "clay loam", "sandy clay loam", "sandy loam", "loamy sand", "loam", "sand")[r2$Soiltype],
		irrigated = r2$IrrigSrc != 4,
		irrigation_source = c("canal", "groundwater", "groundwater", "none")[r2$IrrigSrc],
		land_tenure = c("owned", "sharecropped", "rented-in", "rented-out")[r2$Tenure]
	)
	farm <- data.frame(
		hhid = d2$hhid,
		farmland_owned = ifelse(d2$land_tenure %in% c("owned", "rented-out"), d2$area, 0),
		farmland_rentedin = ifelse(d2$land_tenure %in% c("sharecropped", "rented-in"), d2$area, 0),
		farmland_rentedout = ifelse(d2$land_tenure %in% "rented-out", d2$area, 0)
	)
	farm <- aggregate(. ~ hhid, farm, sum)
	d2$area <- NULL

	## material inputs of the selected plots
	r3a <- unique(r3)
	id <- data.frame(
		hhid = paste(r3a$District, r3a[["Type...1"]], r3a$Farmer, sep="-"),
		parcel = r3a$Parcel,
		plot = r3a$Plot,
		season = c("kharif", "rabi")[r3a$Season]
	)
	# empty cells are inputs that were not used
	z <- r3a[, sapply(r3a, is.numeric)]
	z[is.na(z)] <- 0
	area <- r3a$Area

	# grades in the code description are N-P2O5-K2O. The fertilizers are urea, super (16% P2O5), DAP, potash (60% K2O),
	# Gromor (28-28-0), Rocord (unknown), ammonium sulfate and Iffco (10-26-26). All amounts are in kg
	ftype <- cbind(
		ifelse(z[["Fert1Qty...22"]] > 0, "urea", NA),
		ifelse(z[["Fert3Qty...26"]] > 0, "SSP", NA),
		ifelse(z[["Fert3Qty...30"]] > 0, "DAP", NA),
		ifelse(z[["Fert3Qty...34"]] > 0, "KCl", NA),
		ifelse(z[["Fert2Qty...38"]] > 0, "NP", NA),
		ifelse(z[["Fert3Qty...42"]] > 0, "unknown", NA),
		ifelse(z[["Fert3Qty...46"]] > 0, "DAS", NA),
		ifelse(z[["Fert2Qty...50"]] > 0, "NPK", NA)
	)
	rocord <- z[["Fert3Qty...42"]] > 0
	d3 <- data.frame(id,
		seed_rate = z$SeedQty / area,
		seed_cost = z[["SeedCost...12"]] / area,
		# FYM is also given in kg, using 100 kg for a quintal, 600 kg for a tractor load and 300 kg for a cartload
		OM_amount = z[["x...17"]] / area,
		OM_cost = z[["Fert2Cost...18"]] / area,
		N_fertilizer = ifelse(rocord, NA, (0.46 * z[["Fert1Qty...22"]] + 0.18 * z[["Fert3Qty...30"]] + 0.28 * z[["Fert2Qty...38"]] +
			0.21 * z[["Fert3Qty...46"]] + 0.10 * z[["Fert2Qty...50"]]) / area),
		P_fertilizer = ifelse(rocord, NA, (0.16 * z[["Fert3Qty...26"]] + 0.46 * z[["Fert3Qty...30"]] + 0.28 * z[["Fert2Qty...38"]] +
			0.26 * z[["Fert2Qty...50"]]) / 2.29 / area),
		K_fertilizer = ifelse(rocord, NA, (0.60 * z[["Fert3Qty...34"]] + 0.26 * z[["Fert2Qty...50"]]) / 1.2051 / area),
		fertilizer_amount = rowSums(z[, c("Fert1Qty...22", "Fert3Qty...26", "Fert3Qty...30", "Fert3Qty...34", "Fert2Qty...38", "Fert3Qty...42", "Fert3Qty...46", "Fert2Qty...50")]) / area,
		fertilizer_cost = rowSums(z[, c("Fert2Cost...23", "Fert3Cost...27", "Fert3Cost...31", "Fert3Cost...35", "Fert2Cost...39", "Fert3Cost...43", "Fert3Cost...47", "Fert2Cost...51")]) / area,
		fertilizer_type = apply(ftype, 1, \(x) paste(x[!is.na(x)], collapse=";")),
		land_prep_cost = rowSums(z[, c("HireTrCost...76", "HireTrCost...81", "HireBullCost", "LPFuelCost")]) / area,
		equipment_cost = rowSums(z[, c("HireTrCost...76", "HireTrCost...81", "IrFuelCost...98")]) / area,
		tractor = z[["OwnTrQty...73"]] + z[["HireTrQty...75"]] > 0,
		tiller = z[["OwnTrQty...78"]] + z[["HireTrQty...80"]] > 0,
		animal = z$OwnBullQty + z$HireBullQty > 0
	)
	d3$OM_used <- d3$OM_amount > 0
	d3$OM_type <- ifelse(d3$OM_used, "farmyard manure", "none")
	d3$fertilizer_used <- d3$fertilizer_amount > 0
	d3$fertilizer_type[!d3$fertilizer_used] <- "none"
	traction <- cbind(ifelse(d3$tractor, "tractor", NA), ifelse(d3$tiller, "power tiller", NA), ifelse(d3$animal, "animal", NA))
	d3$land_prep_traction <- apply(traction, 1, \(x) paste(x[!is.na(x)], collapse=";"))
	d3$land_prep_traction[d3$land_prep_traction == ""] <- NA
	d3$tractor <- d3$tiller <- d3$animal <- NULL

	## pesticides. All are in the columns for insecticides, but butachlor is a herbicide. The fungicides in the code description were not used
	pesticides <- data.frame(
		code = c(1:15, 17),
		group = c("insecticide", "insecticide", "insecticide", "herbicide", "insecticide", "insecticide", "insecticide", "insecticide", "insecticide", "insecticide", "insecticide", "insecticide",
			"insecticide", "insecticide", "insecticide", "insecticide"),
		product = c("phosphamidon", "carbofuran", "phorate", "butachlor", "chlorpyrifos", "monocrotophos", "endosulfan", "endosulfan", "carbaryl", "lambda-cyhalothrin", "unknown", "lindane",
			"dimethoate", "quinalphos", "unknown", "methyl parathion")
	)
	pest <- rbind(
		data.frame(id, code = as.character(r3a[["Type...52"]]), cost = z[["Cost...55"]] / area),
		data.frame(id, code = as.character(r3a[["Type...56"]]), cost = z[["Cost...59"]] / area),
		data.frame(id, code = as.character(r3a[["Type...60"]]), cost = z[["Cost...63"]] / area),
		data.frame(id, code = as.character(r3a[["Type...64"]]), cost = z[["Cost...67"]] / area)
	)
	pest$code[pest$code %in% "super killer"] <- "15"
	pest <- merge(pest, pesticides, by="code")
	key <- c("hhid", "parcel", "plot", "season")
	for (g in c("insecticide", "herbicide")) {
		p <- pest[pest$group == g, ]
		cost <- aggregate(p["cost"], p[key], sum)
		product <- aggregate(p["product"], p[key], \(x) paste(sort(unique(x)), collapse=";"))
		p <- merge(cost, product, by=key)
		p$used <- TRUE
		names(p)[5:7] <- paste0(g, c("_cost", "_product", "_used"))
		d3 <- merge(d3, p, by=key, all.x=TRUE)
		none <- is.na(d3[[paste0(g, "_used")]])
		d3[none, paste0(g, "_used")] <- FALSE
		d3[none, paste0(g, "_product")] <- "none"
		d3[none, paste0(g, "_cost")] <- 0
	}

	## labour of the selected plots, in person-days. F is family, H is hired
	r4a <- r4
	names(r4a) <- trimws(names(r4a))
	d4 <- data.frame(
		hhid = paste(r4a$District, r4a$Type, r4a$Farmer, sep="-"),
		parcel = r4a$Parcel,
		plot = r4a$Plot,
		season = c("kharif", "rabi")[r4a$Season],
		plot_labour_hh = rowSums(r4a[, c("SBF", "PlowF", "CEF", "ThinF", "BeushF", "FertF", "HWF", "HerbF", "IrrF", "HarvF", "ThrF", "HaulF")]),
		plot_labour_hired = rowSums(r4a[, c("SBH", "PlowH", "CEH", "ThinH", "BeushH", "FertH", "HWH", "HerbH", "IrrH", "HarvH", "ThrH", "HaulH")]),
		weeding_labour = r4a$HWF + r4a$HWH,
		weeding_labour_cost = r4a$HWLCost,
		fertilizer_labour = r4a$FertF + r4a$FertH,
		labour_cost = rowSums(r4a[, c("SBLCost", "PlowLCost", "CELCost", "ThinLCost", "BeushLCost", "FertLCost", "HWLCost", "HerbLCost", "IrrLCost", "HarvLCost", "ThrLCost", "HaulLCost")])
	)
	# one plot is there twice with different amounts of labour
	i <- d4$hhid == "Angul-S-15" & d4$parcel == 2 & d4$plot == 2
	d4 <- d4[!i, ]

	## households
	head <- r5[r5$Relation %in% "0", ]
	d5 <- data.frame(
		hhid = paste(head$District, head$Type, head[["Farmer...5"]], sep="-"),
		district = head$District,
		ivillage = as.integer(head$Village),
		farm_size_class = unname(c(Mg="marginal", S="small", M="medium", L="large")[head$Type]),
		age = as.numeric(head$Age),
		sex = c("male", "female")[as.integer(head$Sex)],
		education_years = as.numeric(head$SchoolYrs),
		occupation = c("farming", "salaried job", "service", "private business", "student", "household work", "household work and cultivation")[match(head$Occup1, 1:7)]
	)
	members <- data.frame(hhid = paste(r5$District, r5$Type, r5[["Farmer...5"]], sep="-"))
	members <- aggregate(data.frame(hh_size = members$hhid), members, length)
	d5 <- merge(d5, members, by="hhid", all.x=TRUE)
	d5 <- merge(d5, farm, by="hhid", all.x=TRUE)

	# village polygons in https://github.com/datta07/INDIAN-SHAPEFILES. Bhuintikira and Gadtiapalli were not found
	geo <- data.frame(
		district = c("Cuttack", "Bargarh", "Bargarh", "Bargarh", "Bargarh", "Puri", "Puri", "Puri", "Jagatsinghpur", "Jagatsinghpur", "Angul", "Nuapada"),
		ivillage = c(1, 1, 2, 3, 4, 1, 2, 3, 1, 2, 1, 1),
		adm2 = c("Cuttack", "Bargarh", "Bargarh", "Bargarh", "Bargarh", "Puri", "Puri", "Puri", "Jagatsinghapur", "Jagatsinghapur", "Anugul", "Nuapada"),
		location = c("Pikala", "Godabhanga", "Bhuintikira", "Gadtiapalli", "Kujapalli", "Khandighar", "Rua", "Talajanga", "Ersama", "Siha", "Baluakata", "Mahua Bhat"),
		longitude = c(86.1234, 83.8356, 83.7685, 83.7685, 83.8442, 85.7357, 85.7502, 85.8083, 86.4159, 86.3968, 85.0941, 82.5516),
		latitude = c(20.5088, 21.4221, 21.4448, 21.4448, 21.4007, 19.9064, 19.9118, 19.8564, 20.1996, 20.1923, 20.7755, 20.7836),
		geo_uncertainty = c(1500, 1500, 22000, 22000, 1500, 1500, 1500, 1500, 1500, 1500, 1500, 1500)
	)
	d5 <- merge(d5, geo, by=c("district", "ivillage"), all.x=TRUE)
	d5$district <- d5$ivillage <- NULL

	## share of the harvest that was sold, by household and crop
	hh6 <- paste(r6$District, r6$Type, r6$Farmer, sep="-")
	d6 <- rbind(
		data.frame(hhid = hh6, crop = "rice", sold = r6$RiceQty),
		data.frame(hhid = hh6, crop = "mung bean", sold = r6$GgramQty),
		data.frame(hhid = hh6, crop = "black gram", sold = r6$BgramQty),
		data.frame(hhid = hh6, crop = "jute", sold = r6$JuteQty),
		data.frame(hhid = hh6, crop = "groundnut", sold = r6$GnutQty),
		data.frame(hhid = hh6, crop = "pigeon pea", sold = r6$ArharQty)
	)
	d6 <- merge(d6, aggregate(production ~ hhid + crop, d1, sum), by=c("hhid", "crop"))
	d6$percentage_sold <- 100 * 100 * d6$sold / d6$production
	d6 <- d6[which(d6$percentage_sold <= 100), c("hhid", "crop", "percentage_sold")]

	d <- merge(d1, d2, by=c("hhid", "parcel", "plot"), all.x=TRUE)
	d <- merge(d, d3, by=key, all.x=TRUE)
	d <- merge(d, d4, by=key, all.x=TRUE)
	d <- merge(d, d5, by="hhid", all.x=TRUE)
	d <- merge(d, d6, by=c("hhid", "crop"), all.x=TRUE)

	d$labour <- (d$plot_labour_hh + d$plot_labour_hired) / d$field_size
	d$weeding_labour <- d$weeding_labour / d$field_size
	d$weeding_labour_cost <- d$weeding_labour_cost / d$field_size
	d$fertilizer_labour <- d$fertilizer_labour / d$field_size
	d$labour_cost <- d$labour_cost / d$field_size

	d$country <- "India"
	d$adm1 <- "Odisha"
	d$geo_from_source <- FALSE
	d$geo_source <- "https://github.com/datta07/INDIAN-SHAPEFILES"
	d$survey_year <- 2005L
	d$currency <- "INR"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE

	d$parcel <- d$plot <- d$mvtv <- d$variety_code <- d$plantmonth <- d$harvestmonth <- d$production <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
