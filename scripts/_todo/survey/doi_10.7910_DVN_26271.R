# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_size_class: size class that was used to sample the households (marginal, small, medium, large)

carob_script <- function(path) {

"
Socio-economic dynamics of rice production system in rainfed areas of Uttar Pradesh

The objectives of the project are: (1) to analyze the spatial patterns of rice productivity growth in the context of broader changes taking place in agriculture; (2) to analyze the patterns of rice technology adoption, constraints to adoption and importance of rice in rural livelihoods; and (3) to draw implications for technology design and policy reforms needed to accelerate rice productivity growth.
"

issues <- "
	The land use data are for 2000-2001, but the documentation has 1999-2000 as the survey year.
	Some labour data were imputed by the authors (such as 50 days/ha for transplanting); these are not flagged in the data.
	Two amounts of 'Zn' (3000 and 15000 kg) for wheat were assumed to be farmyard manure.
	The village Sisaura was not located; its coordinates are for the Phakharpur block.
	The irrigation source of 160 of 404 parcels has code 0, which is not in the code description.
"

notes <- "
	IRRI and NDUAT survey of 200 households in 20 villages in 4 blocks, stratified by farm size, in 2000-2001.
	One record for each season, plot and crop (Landuse.XLS). Fallow plots and plots without a crop (47) were removed.
	yield = production / area, as reported by the farmers. Production was in quintals of 100 kg.
	Mixed crops have one record for each crop, if the harvest of each crop was reported. Yield is for the whole plot area.
	Yield is NA if only the total harvest of mixed crops was given, and for sugarcane with mustard (order not clear).
	Crops lost to flood have a yield of 0. Other zero harvests are NA.
	Impossible yields were set to NA: two of rice (14.4 and 25 t/ha), two of sugarcane, one of lentil and one of mustard.
	The yields of wheat (22.5 t/ha) and mustard on a plot of 0.01 ha are NA; the area must be wrong.
	A pigeon pea harvest of 45 quintal was changed to 0.45, the amount in the disposal data.
	Lahi, mustard and alsi (linseed) have one code and are 'mustard'. Onion and garlic have one code and are 'onion'.
	planting_date is the year of the season; there are no data on planting or harvest dates.
	Inputs and labour were asked for one rice plot, and for one rabi crop, for each household.
	The rates per ha were used for all plots of the parcel with the same rice variety, or with the same crop.
	Five households with inputs for wheat do not have wheat in the land use data; these were not used.
	N, P and K are computed from the products and the grades in the code description.
	Labour is in person-days; children are counted as adults. labour_cost is for hired labour.
	land_prep_cost is for hired tractors and bullocks, and fuel. equipment_cost is for hired tractors and fuel.
	percentage_sold and crop_price are by household and crop (Disposal.XLS). Prices below 10 were in Rs/kg.
	Household data are for the head. BHC is lindane. Active ingredients are from the code description.
	Coordinates are centroids of village polygons. The blocks are Nautanwa, Mithaura, Phakharpur and Shivpur.
	NOT PROCESSED: other household members, assets, income, credit, migration, by-product use, constraints, changes in crops and technology, and market access.
"

	uri <- "doi:10.7910/DVN/26271"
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
	f3 <- ff[basename(ff) == "Riceinp.xls"]
	f4 <- ff[basename(ff) == "NonRiceInp.xls"]
	f5 <- ff[basename(ff) == "HHInfo99.XLS"]
	f6 <- ff[basename(ff) == "Disposal.XLS"]

	# land use, parcels and farms
	r1 <- carobiner::read.excel(f1, sheet="Landuse", skip=7, col_types="text")
	r2 <- carobiner::read.excel(f2, sheet="LandDescrip", skip=5, guess_max=10000)
	r3 <- carobiner::read.excel(f2, sheet="Landhold", skip=7, guess_max=10000)
	# material inputs and labour. The names of repeated columns get the column number
	r4 <- as.data.frame(carobiner::read.excel(f3, sheet="Material", skip=5, guess_max=10000))
	r5 <- as.data.frame(carobiner::read.excel(f3, sheet="Labor", skip=6, guess_max=10000))
	r6 <- as.data.frame(carobiner::read.excel(f4, sheet="Material", skip=5, guess_max=10000))
	r7 <- as.data.frame(carobiner::read.excel(f4, sheet="Labor(Hired-Family)", skip=6, guess_max=10000))
	# households and sales
	r8 <- carobiner::read.excel(f5, sheet="HHInfo", skip=6, col_types="text")
	r9 <- carobiner::read.excel(f6, sheet="Disposal", skip=6, col_types="text")

	## codes
	# mixed crops are in the order of the code description. Codes 0 and 11 are plots without a crop
	crops <- c("1"="rice", "2"="mung bean", "3"="horse gram", "4"="vegetable", "5"="wheat", "6"="maize;pigeon pea;black gram", "7"="berseem clover", "8"="lentil;mustard", "9"="sugarcane",
		"10"="pointed gourd", "12"="mustard", "13"="lentil", "14"="maize;black gram", "15"="pigeon pea;maize;black gram;kenaf", "16"="pigeon pea;maize;black gram;kenaf;pearl millet",
		"17"="maize;pigeon pea", "18"="maize;black gram;kenaf;pearl millet", "19"="coriander", "20"="barley", "21"="pea;mustard", "22"="maize;black gram;kenaf",
		"23"="pigeon pea;black gram;pearl millet", "24"="maize;black gram;kenaf;pearl millet", "25"="maize", "26"="onion", "27"="maize;black gram;pearl millet", "28"="pea",
		"29"="maize;pearl millet;pigeon pea", "30"="maize;pearl millet", "31"="sorghum", "32"="black gram", "33"="wheat;mustard", "34"="pigeon pea", "35"="forage crop", "36"="potato",
		"37"="sugarcane;mustard", "38"="maize", "39"="maize", "40"="pearl millet", "41"="chickpea", "42"="kenaf", "43"="lentil;mustard;pea;linseed", "44"="lentil;mustard;linseed",
		"45"="pea;lentil;mustard", "46"="cucumber", "47"="pigeon pea")
	parts <- c(rice="grain", wheat="grain", maize="grain", barley="grain", "pearl millet"="grain", "mung bean"="seed", "horse gram"="seed", "pigeon pea"="seed", "black gram"="seed", lentil="seed",
		mustard="seed", pea="seed", chickpea="seed", linseed="seed", coriander="seed", "berseem clover"="aboveground biomass", "forage crop"="aboveground biomass", sorghum="aboveground biomass",
		sugarcane="stems", kenaf="stems", "pointed gourd"="fruit", cucumber="fruit", onion="bulbs", potato="tubers")
	rice <- c("Mahsuri", "Sarjoo-52", "CR 1009", "NDR 118", "Indrasan", "Pankaj", "Pant-4", "Pant-10", "Hybrid", "Bisunparag", "NDR 359", "Sita", "Saket-4", "Sabitri", "NDR 80/97", "IR 64/49", "Sarjoo-49", "Usha", "Prasad", "Basmati", "IR 8")
	local <- c("Didei", "Bindesari", "Belas", "Chaurasia", "Ramkajra", "Mala", "China-4", "Malesia", "Parhani", "Kanchchi Masuri", "Orissawa", "Kalanamak", "Sardar", "Chaini", "Jarhan", "Satha", "Saraji", "Dhaniya", "Nagendra")
	wheat <- c("HD 2285", "Malviya 234", "U.P. 2003", "Lok-1", "U.P. 2338", "R.R. 21", "Raj 1734", "H.P. 343", "Kundan", "PBW 154", "HP 2329", "PBW 343/354", "U.P. 1209", "K 8804", "Sangam", "Sonak")
	cane <- c("COS 91269", "COS 1158", "COS 767", "L.K.", "COS 7918", "COS 95222", "COS 95229", "U.P. 9530", "COS 96260", "COS 91269", "COS 9162", "COS 88230", "COS 94423", "COS 9436", "BO-70")
	varieties <- rbind(
		data.frame(crop="rice", vcode=c(1:length(rice), 1000 + 1:length(local)), variety=c(rice, local)),
		data.frame(crop="wheat", vcode=1:length(wheat), variety=wheat),
		data.frame(crop="sugarcane", vcode=1:length(cane), variety=cane),
		data.frame(crop=c("mustard", "mustard", "mustard", "lentil", "maize", "onion", "onion", "potato", "potato", "pigeon pea", "black gram", "pea"),
			vcode=c(1, 2, 3, 2, 1, 1, 2, 1, 2, 1, 2, 1),
			variety=c("Varuna", "NDR 8501", "T-9", "Pant L-406", "Ganga Safed", "Pusa", "Nasik", "Kufri Badshah", "Kufri Lalima", "Bahar", "T9", "Rachana"))
	)
	products <- data.frame(
		code = c(1:6, 8),
		type = c("urea", "SSP", "DAP", "KCl", "NPK", "NP", "ZnSO4"),
		N = c(46, 0, 18, 0, 10, 28, 0),
		P2O5 = c(0, 16, 46, 0, 26, 28, 0),
		K2O = c(0, 0, 0, 58, 26, 0, 0)
	)
	seasons <- c("early wet", "kharif", "rabi", "summer")

	## land use
	d1 <- data.frame(
		rec = 1:nrow(r1),
		hhid = r1$Farmer,
		village = as.integer(r1$Village),
		parcel = as.integer(r1$Parcel),
		field_id = paste0(r1$Parcel, ifelse(is.na(r1$Plot), "", paste0("-", r1$Plot)), ifelse(is.na(r1$Subplot), "", paste0("-", r1$Subplot))),
		season = seasons[as.integer(r1$Season)],
		code = as.integer(r1$Crop),
		vcode = as.integer(r1$Variety),
		variety_type = c("1"="improved", "2"="traditional")[r1$MVTV],
		field_size = round(as.numeric(r1$Area), 4),
		planting_method = c("1"="broadcasting", "2"="line sowing", "3"="transplanting")[r1$CEMethod],
		prod = r1$Prod,
		byprod = r1$Byprod,
		stress = ifelse(grepl("due to flood", r1$...18), "flood", NA)
	)
	d1 <- d1[d1$code %in% names(crops), ]
	d1$prod[d1$hhid == "134" & d1$code == 34 & d1$prod == "45"] <- "0.45"

	# the harvest of mixed crops is given as "2.0+0.5", or for a part of a parcel as "(8+3.25)*(.25/1.25)", with some decimal commas.
	# "GF" is green fodder, and "Nill" is zero
	x <- gsub("Nill", "0", gsub(" |G\\.?F\\.?", "", gsub(",", ".", d1$prod)))
	part <- rep(1, length(x))
	i <- grepl("\\*", x)
	ratio <- strsplit(gsub(".*\\*\\(|\\)", "", x[i]), "/")
	part[i] <- sapply(ratio, \(v) as.numeric(v[1]) / as.numeric(v[2]))
	# two plots with half of the harvest: "(0.5+0.2+0.1)/2" and "(0.5+0.2+0.1)/.2"; also "(5.5+2.5)/2"
	i <- grepl("\\)/\\.?2$", x)
	part[i] <- 0.5
	x <- strsplit(gsub("[()]|\\*.*|\\)/.*", "", x), "+", fixed=TRUE)
	mix <- strsplit(crops[as.character(d1$code)], ";")
	harvest <- lapply(1:length(mix), \(i) {
		n <- length(mix[[i]])
		data.frame(rec=d1$rec[i], crop=mix[[i]],
			intercrops=if (n == 1) NA else sapply(1:n, \(j) paste(mix[[i]][-j], collapse=";")),
			harvest=if (length(x[[i]]) == n) part[i] * as.numeric(x[[i]]) else NA)
	})
	d1 <- merge(d1, do.call(rbind, harvest), by="rec")
	d1$intercropped <- !is.na(d1$intercrops)
	d1$harvest[d1$code == 37] <- NA
	# 2.45 quintal of wheat and mustard on 0.01 ha
	d1$harvest[d1$hhid == "191" & d1$parcel == 2 & d1$code == 33] <- NA

	d1$yield_part <- unname(parts[d1$crop])
	# quintal is 100 kg
	d1$yield <- 100 * d1$harvest / d1$field_size
	d1$yield[d1$yield %in% 0 & is.na(d1$stress)] <- NA
	highest <- c(rice=14000, sugarcane=300000, lentil=5000, mustard=5000)[d1$crop]
	d1$yield[which(d1$yield > highest)] <- NA
	i <- !d1$intercropped & grepl("^[0-9.]+$", d1$byprod)
	d1$fwy_residue <- NA
	d1$fwy_residue[i] <- 100 * as.numeric(d1$byprod[i]) / d1$field_size[i]
	d1 <- merge(d1, varieties, by=c("crop", "vcode"), all.x=TRUE)
	d1$variety[d1$intercropped] <- NA
	d1$variety_type[d1$intercropped] <- NA

	## parcels
	d2 <- data.frame(
		hhid = as.character(r2$Farmer),
		parcel = r2$Parcel,
		land_type = c("upland", "medium", "lowland")[r2$Topog],
		soil_texture = c("clay", "sandy loam", "loam", "clay loam")[r2$Soiltype],
		soil_quality = c("good", "average", "poor", "poor")[r2$LandQlty],
		irrigated = c(NA, TRUE, TRUE, TRUE, FALSE)[r2$IrrigSrc + 1],
		irrigation_source = c(NA, "canal", "groundwater", "groundwater", "none")[r2$IrrigSrc + 1],
		land_tenure = c("owned", "sharecropped", "rented-in")[r2$Tenure]
	)

	## inputs for one rice plot of each household
	id <- data.frame(
		id = paste0("r", 1:nrow(r4)),
		hhid = as.character(r4$Farmer),
		parcel = r4$Parcel,
		season = seasons[r4$Season],
		code = 1L,
		vcode = r4$Varname,
		area = r4$Area
	)
	z <- r4
	i <- sapply(z, is.numeric)
	z[i][is.na(z[i])] <- 0
	cost <- c("Fert2Cost...18", "Fert2Cost...22", "Fert3Cost")
	fert <- lapply(1:3, \(i) data.frame(id=id$id, area=id$area, code=z[[paste0("Fert", i, "Type")]], amount=z[[paste0("Fert", i, "Qty")]], cost=z[[cost[i]]]))
	pest <- rbind(
		data.frame(id=id$id, area=id$area, code=z$Ins1Type, cost=z$Ins1Cost),
		data.frame(id=id$id, area=id$area, code=z$Herb1Type, cost=z$Herb1Cost)
	)
	d3 <- data.frame(id,
		seed_rate = z$SeedQty / id$area,
		seed_cost = z$SeedCost / id$area,
		land_prep_cost = (z$HireTrCost + z$HireBullCost + z$LPFuelCost) / id$area,
		equipment_cost = (z$HireTrCost + z$LPFuelCost) / id$area,
		irrigation_cost = z$IrFuelCost / id$area,
		land_prep_traction = c(NA, "tractor", "animal", "tractor;animal")[1 + (z$OwnTrQty + z$HireTrQty > 0) + 2 * (z$OwnBullQty + z$HireBullQty > 0)]
	)
	l <- r5
	names(l)[-(1:10)] <- paste0("lab.", names(l)[-(1:10)])
	hh <- grep("^lab.*F(M|F|Ch)$", names(l), value=TRUE)
	hired <- grep("^lab.*H(M|F|Ch)$", names(l), value=TRUE)
	costs <- grep("LCost$", names(l), value=TRUE)
	i <- c(hh, hired, costs)
	l[i][is.na(l[i])] <- 0
	labour <- data.frame(
		hhid = as.character(l$Farmer),
		labour_hh = rowSums(l[hh]) / l$Area,
		labour_hired = rowSums(l[hired]) / l$Area,
		labour_cost = rowSums(l[costs]) / l$Area,
		weeding_labour = rowSums(l[grep("^lab.HW[FH](M|F|Ch)$", names(l))]) / l$Area,
		weeding_labour_cost = l$lab.HWLCost / l$Area,
		fertilizer_labour = rowSums(l[grep("^lab.Fert[FH](M|F|Ch)$", names(l))]) / l$Area
	)
	d3 <- merge(d3, labour, by="hhid", all.x=TRUE)

	## inputs for one rabi crop of each household
	z <- r6[!is.na(r6$Crop), ]
	i <- sapply(z, is.numeric)
	z[i][is.na(z[i])] <- 0
	# price and amount were switched for DAP (100 kg for 9 Rs/kg)
	i <- z$Farmer == 23 & z$Fert2Price == 100 & z$Fert2Qty == 9
	z$Fert2Qty[i] <- 100
	# large amounts of "Zn" are assumed to be farmyard manure
	z$Fert3Type[z$Fert3Type == 8 & z$Fert3Qty > 1000] <- 7
	id <- data.frame(
		id = paste0("n", 1:nrow(z)),
		hhid = as.character(z$Farmer),
		parcel = z$Parcel,
		season = seasons[z$Season],
		code = as.integer(z$Crop),
		area = z$area
	)
	cost <- c("Fert2Cost...13", "Fert2Cost...17", "Fert3Cost")
	fert <- c(fert, lapply(1:3, \(i) data.frame(id=id$id, area=id$area, code=z[[paste0("Fert", i, "Type")]], amount=z[[paste0("Fert", i, "Qty")]], cost=z[[cost[i]]])))
	d4 <- data.frame(id,
		seed_rate = z$SeedQty / id$area,
		seed_cost = z$SeedCost / id$area,
		land_prep_cost = (z$HireTrCost + z$HireBullCost + z$LPFuelCost) / id$area,
		equipment_cost = (z$HireTrCost + z$LPFuelCost) / id$area,
		irrigation_cost = z$IrFuelCost / id$area,
		land_prep_traction = c(NA, "tractor", "animal", "tractor;animal")[1 + (z$OwnTrQty + z$HireTrQty > 0) + 2 * (z$OwnBullQty + z$HireBullQty > 0)]
	)
	l <- r7[!is.na(r7$Crop), ]
	hh <- grep("Fam(\\.\\.\\.[0-9]+)?$", names(l), value=TRUE)
	hired <- grep("Hire(\\.\\.\\.[0-9]+)?$", names(l), value=TRUE)
	costs <- grep("Cost(\\.\\.\\.[0-9]+)?$", names(l), value=TRUE)
	i <- c(hh, hired, costs)
	l[i][is.na(l[i])] <- 0
	labour <- data.frame(
		hhid = as.character(l$Farmer),
		code = as.integer(l$Crop),
		labour_hh = rowSums(l[hh]) / l$Area,
		labour_hired = rowSums(l[hired]) / l$Area,
		labour_cost = rowSums(l[costs]) / l$Area,
		weeding_labour = (l$WeedFam + l$WeedHire) / l$Area,
		weeding_labour_cost = l$WeedCost / l$Area,
		fertilizer_labour = (l$FertFam + l$FertHire) / l$Area
	)
	d4 <- merge(d4, labour, by=c("hhid", "code"), all.x=TRUE)

	## fertilizers, for all crops. Farmyard manure is listed as a fertilizer (code 7)
	fert <- do.call(rbind, fert)
	i <- fert$code == 7
	manure <- data.frame(id=fert$id[i], OM_amount=fert$amount[i] / fert$area[i])
	fert <- merge(fert, products, by="code")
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

	## pesticides. Butachlor is a herbicide, but was also reported as an insecticide. One product for each plot
	pest <- pest[pest$code > 0, ]
	i <- pest$code == 1
	herbicide <- data.frame(id=pest$id[i], herbicide_product="butachlor", herbicide_cost=pest$cost[i] / pest$area[i])
	insecticide <- data.frame(id=pest$id[!i], insecticide_product=c(NA, "lindane", "lindane", NA, "malathion")[pest$code[!i]], insecticide_cost=pest$cost[!i] / pest$area[!i])

	d <- carobiner::bindr(
		merge(d1[d1$code == 1, ], d3, by=c("hhid", "parcel", "season", "code", "vcode"), all.x=TRUE),
		merge(d1[d1$code != 1, ], d4, by=c("hhid", "parcel", "season", "code"), all.x=TRUE)
	)
	d <- merge(d, d5, by="id", all.x=TRUE)
	d <- merge(d, manure, by="id", all.x=TRUE)
	d <- merge(d, herbicide, by="id", all.x=TRUE)
	d <- merge(d, insecticide, by="id", all.x=TRUE)
	d <- merge(d, d2, by=c("hhid", "parcel"), all.x=TRUE)

	# plots with input data, but without fertilizer, manure or pesticides
	inputs <- !is.na(d$id)
	d$fertilizer_used <- ifelse(inputs, !is.na(d$fertilizer_type), NA)
	d$insecticide_used <- ifelse(inputs, !is.na(d$insecticide_product), NA)
	d$herbicide_used <- ifelse(inputs, !is.na(d$herbicide_product), NA)
	d$OM_used <- ifelse(inputs, !is.na(d$OM_amount), NA)
	d$OM_type <- c("none", "farmyard manure")[d$OM_used + 1]
	d$OM_amount[d$OM_used %in% FALSE] <- 0
	d$fertilizer_type[d$fertilizer_used %in% FALSE] <- "none"
	d$insecticide_product[d$insecticide_used %in% FALSE] <- "none"
	d$herbicide_product[d$herbicide_used %in% FALSE] <- "none"
	d[d$fertilizer_used %in% FALSE, c("fertilizer_amount", "fertilizer_cost", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- 0
	d$insecticide_cost[d$insecticide_used %in% FALSE] <- 0
	d$herbicide_cost[d$herbicide_used %in% FALSE] <- 0
	# costs were only reported if the seed was bought
	d$seed_cost[d$seed_cost %in% 0] <- NA
	d$seed_rate[d$seed_rate %in% 0] <- NA
	# one amount of wheat seed is impossible (2150 kg/ha)
	d$seed_rate[which(d$crop == "wheat" & d$seed_rate > 1000)] <- NA
	# some parcels that were rainfed, or with an unknown source, had costs for irrigation
	i <- which(d$irrigation_cost > 0 & !(d$irrigated %in% TRUE))
	d$irrigated[i] <- TRUE
	d$irrigation_source[i] <- "unknown"
	d$labour <- d$labour_hh + d$labour_hired
	d$plot_labour_hh <- d$labour_hh * d$field_size
	d$plot_labour_hired <- d$labour_hired * d$field_size

	## households. Member 1 is the head. Three heads with occupation "student" have NA
	d6 <- data.frame(
		hhid = r8$Farmer,
		member = r8$Member,
		age = as.numeric(r8$Age),
		sex = c("male", "female")[as.integer(r8$Sex)],
		education_years = as.numeric(r8$SchoolYrs),
		occupation = c("farming", "salaried job", "service", "private business", NA, "construction work", "business")[as.integer(r8$Occup1)]
	)
	# one head is 5 years old
	d6$age[d6$member == "1" & d6$age < 10] <- NA
	members <- aggregate(cbind(hh_size=member) ~ hhid, d6, length)
	d6 <- merge(d6[d6$member == "1", names(d6) != "member"], members, by="hhid")
	d7 <- data.frame(
		hhid = as.character(r3$Farmer),
		farm_size_class = unname(c(Mg="marginal", S="small", M="medium", L="large")[r3$Category]),
		farmland_owned = r3$OwnCult + r3$Leasout,
		farmland_rentedin = r3$LeasIn,
		farmland_rentedout = r3$Leasout
	)

	## sales, by household and crop
	price <- as.numeric(r9$Price)
	sales <- data.frame(
		hhid = r9$Farmer,
		crop = crops[r9$Crop],
		produced = as.numeric(r9$Prod),
		sold = as.numeric(r9$QtySold),
		price = ifelse(price < 10, price, price / 100)
	)
	d8 <- aggregate(cbind(produced, sold) ~ hhid + crop, sales, sum)
	d8$percentage_sold <- ifelse(d8$produced > 0, 100 * d8$sold / d8$produced, NA)
	d8 <- merge(d8, aggregate(cbind(crop_price=price) ~ hhid + crop, sales, mean), by=c("hhid", "crop"), all.x=TRUE)
	d8$produced <- d8$sold <- NULL

	d <- merge(d, d6, by="hhid", all.x=TRUE)
	d <- merge(d, d7, by="hhid", all.x=TRUE)
	d <- merge(d, d8, by=c("hhid", "crop"), all.x=TRUE)

	# village polygons in https://github.com/datta07/INDIAN-SHAPEFILES. Sukrauli is the average of two villages. Sisaura was not found
	geo <- data.frame(
		village = 1:20,
		adm2 = rep(c("Maharajganj", "Bahraich"), each=10),
		location = c("Sukrauli", "Deoghatti", "Harakhpur", "Jugauli", "Khairati", "Hardee", "Bhulna", "Rajwal", "Morwan Sonadi", "Baswar",
			"Agnapara", "Nandwal", "Dhakherwa", "Sisaura", "Sarai Jagna", "Intaha", "Matera Kala", "Kotawa", "Chandela Kala", "Behara"),
		longitude = c(83.438, 83.6252, 83.6232, 83.4660, 83.4282, 83.7018, 83.6599, 83.6286, 83.6509, 83.6473,
			81.5446, 81.4603, 81.4683, 81.4875, 81.4986, 81.4562, 81.3948, 81.4611, 81.4644, 81.3734),
		latitude = c(27.458, 27.4337, 27.4206, 27.4726, 27.4023, 27.2738, 27.2518, 27.1404, 27.2279, 27.2406,
			27.4218, 27.3663, 27.3813, 27.4034, 27.3716, 27.7487, 27.7738, 27.8257, 27.7996, 27.7702),
		geo_uncertainty = c(3500, 1500, 1500, 1500, 1500, 1500, 1500, 1500, 1500, 1500, 1500, 1500, 1500, 15600, 1500, 2600, 1500, 2000, 1500, 1500)
	)
	d <- merge(d, geo, by="village", all.x=TRUE)

	d$planting_date <- ifelse(d$season == "summer", "2001", "2000")
	d$survey_year <- 2001L
	d$country <- "India"
	d$adm1 <- "Uttar Pradesh"
	d$geo_from_source <- FALSE
	d$geo_source <- "https://github.com/datta07/INDIAN-SHAPEFILES"
	d$currency <- "INR"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE

	d$village <- d$parcel <- d$rec <- d$id <- d$area <- d$code <- d$vcode <- d$prod <- d$byprod <- d$harvest <- d$labour_hh <- d$labour_hired <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
