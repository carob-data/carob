# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# direct_seeding_type: dry seeding (seeds sown in dry soil) or wet seeding (pre-germinated seeds sown in puddled soil)

## NEW VALUES
# fertilizer_type: NK (17-0-17)
# insecticide_product: azinphos-ethyl, methamidophos
# herbicide_product: piperophos

carob_script <- function(path) {

"
Dry Seeding Rice: The Emerging Trend in Fully Irrigated Area

The objective of the study is to document the changes in rice establishment methods in the command area of UPRIIS. It also aims to examine the economics of the 3 methods of rice establishment; transplanting (TPR), wetseeding (WSR) and dryseeding (DSR) in the irrigated areas and to determine farmer's reasons for their choice of method of rice establishment.
"

	issues <- "
	The variety differs between Form A and Form B for 39 of the 268 subplots with both; Form A was used.
	Production of household 81 (dry, parcel 3): 13750 kg, but 255 cavans of 50 kg is 12750 kg.
	Four plots with transplanted rice were harvested only 8 weeks after planting.
	Active ingredients of Philippine pesticide brands were not checked with product labels.
	The towns of Calabasa, Papaya, Luwang Kupang, Homestead, Minabuyok and Bagong Sikat were inferred.
"

	notes <- "
	One record per household, season, parcel, plot, subplot and crop; land without a crop is not included.
	The wet season is 1998 and the dry season is 1998-99, as in the sheet with the history of planting methods.
	Dates are codes for weeks (four per month) and are given as months.
	Harvest week 73 of household 109 (dry) was changed to 63 (April), as in Form B.
	Inputs, labour and costs (Form B) are available for 268 of the 400 records with rice; the others are NA.
	Harvests of 0 are yield 0 if the cause is given (drought, households 78 and 89), otherwise NA.
	Labour is in person-days (hours / 8) for all operations, including hauling and drying.
	A cost is NA if there was hired labour or a rented machine without a payment.
	Permanent labour is paid with a share of the harvest; this is only included in labour_cost.
	Labour for land preparation is in land_prep_cost; rent of animals and tractors is in equipment_cost.
	Rent of threshers is not reported separately; threshing is in harvest_cost.
	Irrigation cost has the fees of the irrigation agency (NIA) and fuel.
	Fertilizer includes that on the seedbed. Ammonium sulfate has 21% N and 24% S, and superphosphate 12% S.
	N, P, K and S are NA if a fertilizer without a known grade was used, except for foliar and organic products.
	Number of hand weedings of 7, 14 and 20 (households 61, 84 and 68) are NA; these may be persons or hours.
	Soil types are local names: galas (rough), lagkitin (sticky), mestizo (mixed), maganda (good).
	Coordinates are the centroids of the barangays.
	Publication, not found online: Velasco, Cenas and Pandey (2000), a monograph of IRRI.
	NOT PROCESSED
	Amounts of pesticide (product), rodenticides, and hours and fuel of machines.
	Food for workers; reasons for the choice of variety and planting method; planting methods since 1996.
	Income, livestock, other household members, and the opinions of farmers about dry seeding (Form C).
"

	uri <- "doi:10.7910/DVN/26169"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_completion = 75
	)

	f1 <- ff[basename(ff) == "Form A.xls"]
	f2 <- ff[basename(ff) == "Form B.xls"]
	r1 <- carobiner::read.excel(f1, sheet="LInvent-Landuse-Riceland", skip=5)
	r2 <- carobiner::read.excel(f1, sheet="HHInfo", skip=4)
	# Form B has one sheet per operation, all with the same 268 subplots
	sheets <- c("Seedbed", "Plow", "Harrow", "OtherLP", "Cropest", "Fert", "Insect", "Fungi", "Snails", "Rats", "Weed", "Irrig", "Harvest")
	r3 <- lapply(sheets, \(s) carobiner::read.excel(f2, sheet=s, skip=8))

	seasons <- c("wet", "dry")

	## parcels
	varieties <- c("1"="IR64", "3"="PSB Rc10", "5"="IR60", "7"="PSB Rc4", "8"="PSB Rc20", "15"="PSB Rc14", "20"="IR66",
		"26"="IR58", "30"="PSB Rc28", "31"="PSB Rc18", "32"="IR32", "34"="IR54", "36"="PSB Rc18", "37"="PSB Rc14",
		"38"="IR42", "39"="PSB Rc10", "40"="IR52", "41"="IR30", "42"="IR74", "43"="IR74;PSB Rc10", "44"="PSB Rc90",
		"45"="Fancy Rice", "46"="IR56", "47"="PSB Rc30", "50"="IR18;IR42", "51"="IR64;PSB Rc28", "55"="PSB Rc10;PSB Rc18",
		"56"="IR74;PSB Rc28", "57"="IR26", "58"="PSB Rc5;PSB Rc10;PSB Rc28", "59"="IR64;PSB Rc10", "60"="IR64;PSB Rc10",
		"61"="IR56;IR64", "63"="IR64;IR66;PSB Rc10", "64"="Dinorado")
	crops <- c("0"="none", "1"="rice", "2"="maize", "6"="asparagus bean")
	fail <- c("0"="none", "1"="drought", "2"="flood", "3"="rodents", "4"="pests")
	power <- c("1"="animal", "2"="2 wheel tractor", "3"="4 wheel tractor", "12"="2 wheel tractor;animal",
		"13"="4 wheel tractor;animal", "23"="2 wheel tractor;4 wheel tractor")

	# four weeks per month. Week 1 is the first week of January 1998
	week_to_month <- function(w) {
		m <- (w - 1) %/% 4
		ifelse(is.na(w), NA, sprintf("%d-%02d", as.integer(1998 + m %/% 12), as.integer(m %% 12 + 1)))
	}

	d1 <- data.frame(
		hhid = as.character(r1$FARMER),
		season = seasons[r1$SEASON],
		plot_id = paste(r1$PARCEL, r1$PLOT, r1$SUBPLOT, sep="-"),
		crop = unname(crops[as.character(r1$CROP)]),
		plot_size = r1$AREA,
		field_size = r1$PlantArea,
		variety = unname(varieties[as.character(r1$VARIETY)]),
		land_tenure = c("owned", "share tenant", "leasehold", "certificate of land transfer", "mortgaged in", "parents", "agrarian reform beneficiary")[r1$TENURE],
		soil_type = c("galas", "lagkitin", "mestizo", "maganda", "second class", "lupain", "sapang bato", "first class")[r1$SOIL],
		landscape_position = c("plain", "slope", "waterway", "upland", "higher", "lower")[r1$TOPOG],
		# all sources are irrigation (code 4, rainfall, is not used)
		irrigated = TRUE,
		irrigation_source = unname(c("1"="canal", "3"="stream", "12"="canal")[as.character(r1$IRSOURCE)]),
		irrigation_lifting = unname(c("1"="gravity", "2"="motorized pump", "12"="gravity;motorized pump")[as.character(r1$IRSOURCE)]),
		land_prep_date = week_to_month(r1$LPNOWK),
		land_prep_method = ifelse(is.na(r1$NOPLOW), NA, "harrowing;ploughing"),
		land_prep_times = as.integer(r1$NOPLOW + r1$NOHARR),
		land_prep_implement = unname(power[as.character(r1$POWSRCE)]),
		planting_date = week_to_month(r1$CEMNOWK),
		# 73 is a typing error
		harvest_date = week_to_month(ifelse(r1$HARNOWK == 73, 63, r1$HARNOWK)),
		planting_method = c("direct seeding", "direct seeding", "transplanting")[r1$CEMETHOD],
		direct_seeding_type = c("dry seeding", "wet seeding", NA)[r1$CEMETHOD],
		yield = r1$PRODKG / r1$PlantArea,
		crop_price = r1$PRICE,
		stress = unname(fail[as.character(r1$Fail)])
	)
	# maize was sold by contract; the price is for the whole crop
	d1$crop_price[d1$crop %in% "maize"] <- NA
	# failure without a cause (asparagus bean and household 73)
	d1$yield[d1$yield == 0 & !(d1$stress %in% "drought")] <- NA

	# land of the household by season
	land <- data.frame(d1[c("hhid", "season")], cropland = d1$plot_size, cropland_fallow = ifelse(d1$crop %in% "none", d1$plot_size, 0))
	# a plot that was given to a son has no crop code
	land <- land[!is.na(d1$crop), ]
	land <- stats::aggregate(land[-(1:2)], land[1:2], sum)
	d <- d1[!(d1$crop %in% c("none", NA)), ]
	d <- merge(d, land, by=c("hhid", "season"), all.x=TRUE)
	d$plot_size <- NULL

	## operations
	keys <- c("Farmer", "Season", "Parcel", "Plot", "Subplot", "Area")
	b <- lapply(r3, \(r) r[!is.na(r$Farmer), c(keys, grep("Remark|^Area", setdiff(names(r), keys), value=TRUE, invert=TRUE))])
	# columns without a name in the harvest sheet: cost of permanent labour and "PL"
	names(b[[13]])[names(b[[13]]) %in% c("...52", "...53")] <- c("PLCost", "PL")
	b <- lapply(b, \(x) x[!grepl("^\\.\\.\\.", names(x))])
	b <- Reduce(\(x, y) merge(x, y, by=keys), b)

	# payment for work, by operation. No payment (0) if there was no work, and unknown (NA) if the payment is missing
	payment <- function(work, cost) ifelse(is.na(cost) & !is.na(work) & (work > 0), NA, ifelse(is.na(cost), 0, cost))
	# other work for crop establishment has no worker type; it was hired labour if it was paid
	b$OCEHHrs1 <- ifelse(is.na(b$OCECos1), NA, b$OCEHrs1)
	b$OCEFHrs1 <- ifelse(is.na(b$OCECos1), b$OCEHrs1, NA)
	# columns with hours of labour: hired (H), family (F) and exchange (X)
	hired <- grep("HHrs[123]?$", names(b), value=TRUE)
	family <- grep("FHrs[123]?$", names(b), value=TRUE)
	exchange <- grep("XHrs[123]?$", names(b), value=TRUE)
	wages <- cbind(payment(b$SbPHHrs, b$SbPHCos), payment(b$SbFHHrs, b$SbHCos), payment(b$PHHrs, b$PHCos), payment(b$HHHrs, b$HHCos),
		payment(b$OLPHHrs1, b$OLPCost1), payment(b$OLPHHrs2, b$OLPCost2), payment(b$OLPHHrs3, b$OLPCost3),
		payment(b$PulHHrs, b$PulHCost), payment(b$CEHHrs, b$CEHCost), payment(b$ThiHHrs, b$ThiHCos), payment(0, b$OCECos1),
		payment(b$FHHrs, b$FHCost), payment(b$IHHrs, b$IHCost), payment(b$DHHrs, b$DHCost), payment(b$SHHrs, b$SHCost),
		payment(b$RHHrs, b$RHCost), payment(b$HWHHrs, b$HWHCost), payment(b$HeHHrs, b$HeHCost), payment(b$IrrHHrs, b$IrrHCost),
		payment(b$HarHHrs, b$HarHCost), payment(b$ThrHHrs, b$ThrHCost), payment(b$PHAHHrs1, b$PHACost1), payment(b$PHAHHrs2, b$PHACost2),
		payment(b$PHAHHrs3, b$PHACost3))
	# work without a payment is paid with the share of the harvest if there is permanent labour
	pl <- b$PL %in% "PL"

	# rent of animals and tractors. Ownership is 1 (owned), 2 (rented) or 3 (borrowed)
	rent <- cbind(payment(b$Sb2TOwn == 2, b$Sb2TCost), payment(b$Sb4TOwn == 2, b$Sb4TCost), payment(b$P2TOwn == 2, b$P2TCost),
		payment(b$P4TOwn == 2, b$P4TCost), payment(b$HBOwn == 2, b$HBCost), payment(b$H2TOwn == 2, b$H2TCost),
		payment(b$H4TOwn == 2, b$H4TCost), payment(0, b$OLPBCos2), payment(0, b$OLPBCos3))

	seed_sources <- c("own", "market", "cooperative", "borrowed", "exchange with other farmer", "research institute", "landlord", "seed producer", "other farmer")
	d2 <- data.frame(
		hhid = as.character(b$Farmer),
		season = seasons[b$Season],
		plot_id = paste(b$Parcel, b$Plot, b$Subplot, sep="-"),
		crop = "rice",
		seed_rate = b$Seed / b$Area,
		seed_price = b$SeedCos,
		seed_cost = b$Seed * b$SeedCos / b$Area,
		seed_source = seed_sources[b$SeedSrc],
		transplanting_days = b$SeedAge,
		plot_labour_hh = rowSums(b[family], na.rm=TRUE) / 8,
		plot_labour_exchange = rowSums(b[exchange], na.rm=TRUE) / 8,
		plot_labour_hired = rowSums(b[hired], na.rm=TRUE) / 8,
		labour_cost = (rowSums(wages, na.rm=TRUE) + ifelse(pl, b$PLCost, 0)) / b$Area,
		land_prep_cost = rowSums(wages[, 3:7]) / b$Area,
		equipment_cost = rowSums(rent) / b$Area,
		# pulling of seedlings, and transplanting or sowing
		planting_cost = rowSums(wages[, 8:9]) / b$Area,
		harvest_cost = rowSums(wages[, 20:21]) / b$Area,
		fertilizer_app_cost = wages[, 12] / b$Area,
		insecticide_app_cost = wages[, 13] / b$Area,
		herbicide_app_cost = wages[, 18] / b$Area,
		weeding_cost = wages[, 17] / b$Area,
		weeding_labour = rowSums(b[c("HWHHrs", "HWFHrs", "HWXHrs")], na.rm=TRUE) / 8 / b$Area,
		weeding_done = (!is.na(b$HandWeed)) | !is.na(b$HWHHrs) | !is.na(b$HWFHrs) | !is.na(b$HWXHrs),
		weeding_times = as.integer(ifelse(b$HandWeed > 5, NA, b$HandWeed)),
		# unknown if both are missing
		irrigation_cost = ifelse(is.na(b$IrrCost) & is.na(b$IrrFuel), NA, rowSums(b[c("IrrCost", "IrrFuel")], na.rm=TRUE)) / b$Area
	)
	d2$labour_cost[!pl & is.na(rowSums(wages))] <- NA
	d2$plot_labour <- d2$plot_labour_hh + d2$plot_labour_exchange + d2$plot_labour_hired
	d2$weeding_times[!d2$weeding_done] <- 0L
	# weeding without hours is unknown
	d2$weeding_labour[d2$weeding_done & d2$weeding_labour == 0] <- NA

	id <- d2[c("hhid", "season", "plot_id", "crop")]

	## fertilizer. The code list has the grades
	grades <- data.frame(
		code = c(1:4, 6, 9, 11, 12, 13, 14, 18, 21),
		fertilizer_type = c("urea", "DAS", "NPK", "NP", "KCl", "DAP", "foliar", "SSP", "NK", "organic", "SSP", "unknown"),
		N = c(46, 21, 14, 16, 0, 18, 0, 0, 17, 0, 0, NA),
		P2O5 = c(0, 0, 14, 20, 0, 46, 0, 17, 0, 0, 18, NA),
		K2O = c(0, 0, 14, 0, 60, 0, 0, 0, 17, 0, 0, NA),
		S = c(0, 24, 0, 0, 0, 0, 0, 12, 0, 0, 12, NA)
	)
	fert <- function(type, amount, price) {
		data.frame(id, area=b$Area, code=b[[type]], amount=b[[amount]], price=b[[price]])
	}
	# the first three are for the seedbed
	df <- rbind(
		fert("SbFType1", "SbFAmt1", "SbFCost1...34"),
		fert("SbFType2", "SbFAmt2", "SbFCost1...37"),
		fert("SbFType3", "SbFAmt3", "SbFCost1...40"),
		fert("FType1", "FAmt1", "FPrice1"),
		fert("FType2", "FAmt2", "FPrice2"),
		fert("FType3...19", "FAmt3...20", "FPrice3...21"),
		fert("FType3...23", "FAmt3...24", "FPrice3...25"),
		fert("FType3...27", "FAmt3...28", "FPrice3...29")
	)
	df <- merge(df[!is.na(df$code), ], grades, by="code")
	organic <- df$fertilizer_type == "organic"
	df$OM_amount <- ifelse(organic, df$amount / df$area, NA)
	df$fertilizer_amount <- ifelse(organic, 0, df$amount / df$area)
	df$fertilizer_type[organic] <- NA
	df$N_fertilizer <- df$fertilizer_amount * df$N / 100
	df$P_fertilizer <- df$fertilizer_amount * df$P2O5 / 2.29 / 100
	df$K_fertilizer <- df$fertilizer_amount * df$K2O / 1.2051 / 100
	df$S_fertilizer <- df$fertilizer_amount * df$S / 100
	df$fertilizer_cost <- ifelse(organic, 0, df$amount * df$price / df$area)

	paste_na <- function(x) {
		x <- unlist(strsplit(x[!is.na(x)], ";"))
		if (length(x) == 0) NA else paste(sort(unique(x)), collapse=";")
	}
	v <- c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_cost")
	a <- merge(stats::aggregate(df[v], df[names(id)], sum), stats::aggregate(df["fertilizer_type"], df[names(id)], paste_na), by=names(id))
	d2 <- merge(d2, a, by=names(id), all.x=TRUE)
	d2$fertilizer_used <- !is.na(d2$fertilizer_type)
	d2$fertilizer_type[!d2$fertilizer_used] <- "none"
	d2[!d2$fertilizer_used, v] <- 0

	# manure and organic fertilizer were only used on the seedbed
	om <- data.frame(id, OM_type="animal dung", OM_amount=b$SbManure / b$Area)
	om <- rbind(om[!is.na(om$OM_amount), ], data.frame(df[organic, names(id)], OM_type="unknown", OM_amount=df$OM_amount[organic]))
	om <- merge(stats::aggregate(om["OM_amount"], om[names(id)], sum), stats::aggregate(om["OM_type"], om[names(id)], paste_na), by=names(id))
	d2 <- merge(d2, om, by=names(id), all.x=TRUE)
	d2$OM_used <- !is.na(d2$OM_amount)
	d2$OM_amount[!d2$OM_used] <- 0
	d2$OM_type[!d2$OM_used] <- "none"

	## pesticides, by active ingredient. The sheets have different codes
	brands <- rbind(
		data.frame(sheet="H", code=1, class="herbicide", product="2,4-D"),
		data.frame(sheet="H", code=2, class="herbicide", product="butachlor"),
		data.frame(sheet="H", code=3, class="herbicide", product="pretilachlor"),
		data.frame(sheet="H", code=4, class="herbicide", product="butachlor;propanil"),
		data.frame(sheet="H", code=5, class="herbicide", product="oxadiazon"),
		data.frame(sheet="H", code=7, class="herbicide", product="mcpa"),
		data.frame(sheet="H", code=10, class="herbicide", product="2,4-D;piperophos"),
		data.frame(sheet="H", code=11, class="herbicide", product="bispyribac-sodium"),
		data.frame(sheet="H", code=12, class="herbicide", product="cyhalofop-butyl"),
		data.frame(sheet="H", code=13, class="herbicide", product="thiobencarb"),
		data.frame(sheet="H", code=14, class="herbicide", product="glyphosate"),
		data.frame(sheet="H", code=17, class="herbicide", product="2,4-D;thiobencarb"),
		data.frame(sheet="I", code=1, class="insecticide", product="carbaryl"),
		data.frame(sheet="I", code=2, class="insecticide", product="lambda-cyhalothrin"),
		data.frame(sheet="I", code=3, class="insecticide", product="methomyl"),
		data.frame(sheet="I", code=5, class="insecticide", product="endosulfan"),
		data.frame(sheet="I", code=7, class="insecticide", product="azinphos-ethyl"),
		data.frame(sheet="I", code=8, class="insecticide", product="deltamethrin"),
		data.frame(sheet="I", code=c(9, 12), class="insecticide", product="monocrotophos"),
		data.frame(sheet="I", code=10, class="insecticide", product="chlorpyrifos;fenobucarb"),
		data.frame(sheet="I", code=c(11, 42), class="insecticide", product="cypermethrin"),
		data.frame(sheet="I", code=13, class="insecticide", product="carbofuran"),
		data.frame(sheet="I", code=14, class="insecticide", product="fenobucarb"),
		data.frame(sheet="I", code=c(15, 45), class="insecticide", product="isoprocarb"),
		data.frame(sheet="I", code=17, class="molluscicide", product="niclosamide"),
		data.frame(sheet="I", code=20, class="insecticide", product="etofenprox"),
		data.frame(sheet="I", code=c(21, 43), class="insecticide", product="diazinon"),
		data.frame(sheet="I", code=27, class="insecticide", product="methamidophos"),
		data.frame(sheet="I", code=36, class="insecticide", product="fipronil"),
		data.frame(sheet="I", code=44, class="insecticide", product="chlorpyrifos"),
		data.frame(sheet="D", code=49, class="fungicide", product="chlorothalonil"),
		data.frame(sheet="S", code=c(1, 2, 3, 46), class="molluscicide", product="niclosamide"),
		data.frame(sheet="S", code=c(4, 48), class="molluscicide", product="metaldehyde")
	)
	pest <- function(sheet, type, cost) data.frame(id, area=b$Area, sheet=sheet, code=b[[type]], cost=b[[cost]])
	dp <- rbind(
		pest("H", "HeType1", "HeCost1"), pest("H", "HeType2", "HeCost2"), pest("H", "HeType3", "HeCost3"), pest("H", "HeType4", "HeCost4"),
		pest("I", "IType1", "ICost1"), pest("I", "IType2", "ICost2"), pest("I", "IType3", "ICost3"),
		pest("D", "DType1", "DCost1"),
		pest("S", "SType1", "SCost1"), pest("S", "SType2", "SCost2")
	)
	dp <- merge(dp[!is.na(dp$code), ], brands, by=c("sheet", "code"), all.x=TRUE)
	i <- is.na(dp$class)
	dp$class[i] <- c(H="herbicide", I="insecticide", D="fungicide", S="molluscicide")[dp$sheet[i]]
	dp$product[i] <- "unknown"
	dp$cost <- dp$cost / dp$area
	for (cl in c("herbicide", "insecticide", "fungicide", "molluscicide")) {
		x <- dp[dp$class == cl, ]
		a <- merge(stats::aggregate(x["product"], x[names(id)], paste_na), stats::aggregate(x["cost"], x[names(id)], sum, na.action=NULL), by=names(id))
		names(a)[5:6] <- paste0(cl, c("_product", "_cost"))
		d2 <- merge(d2, a, by=names(id), all.x=TRUE)
		used <- !is.na(d2[[paste0(cl, "_product")]])
		d2[[paste0(cl, "_used")]] <- used
		d2[[paste0(cl, "_product")]][!used] <- "none"
		d2[[paste0(cl, "_cost")]][!used] <- 0
	}
	d <- merge(d, d2, by=names(id), all.x=TRUE)

	## household. Each farmer has one record
	dh <- r2[r2$Relation == 0, ]
	dh <- data.frame(
		hhid = as.character(dh$Farmer),
		is_head = TRUE,
		sex = c("male", "female")[dh$Sex],
		age = dh$Age,
		education_years = dh$Educ,
		hh_size = as.integer(table(r2$Farmer)[as.character(dh$Farmer)]),
		barangay = dh$Brgy
	)
	d <- merge(d, dh, by="hhid", all.x=TRUE)

	# centroid and radius (m) of the barangays
	mun <- "Mu\u00f1oz"
	geo <- data.frame(
		barangay = 1:16,
		adm2 = c(mun, mun, mun, "San Jose", "Talavera", "Talavera", "Talavera", "Talavera", "Talavera", "Cabanatuan", "Aliaga", "Talavera", "Jaen", "Jaen", "San Antonio", "San Antonio"),
		location = c("Bantug", "Sapang Cawayan", "Maragol", "Tondod", "Homestead II", "Homestead I", "Minabuyoc", "Bagong Sikat",
			"Pula", "Pula", "Betes", "Bantug", "Hilera", "Calabasa", "Papaya", "Lawang Kupang"),
		longitude = c(120.923, 120.9346, 120.9534, 120.9754, 120.9647, 120.9554, 120.9837, 120.9736, 120.9758, 120.9676, 120.9029, 120.9121, 120.8615, 120.8697, 120.8227, 120.8552),
		latitude = c(15.7223, 15.7114, 15.7133, 15.721, 15.571, 15.5685, 15.5807, 15.5848, 15.5694, 15.5517, 15.5325, 15.551, 15.3897, 15.3444, 15.3229, 15.3471),
		geo_uncertainty = c(2760, 1518, 2182, 1987, 1178, 1273, 1336, 1010, 1329, 1182, 2335, 1597, 1486, 1960, 4111, 1602),
		geo_source = "https://github.com/faeldon/philippines-json-maps"
	)
	d <- merge(d, geo, by="barangay", all.x=TRUE)
	d$barangay <- NULL

	d$country <- "Philippines"
	d$adm1 <- "Nueva Ecija"
	d$geo_from_source <- FALSE
	d$survey_year <- 1998L
	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$record_id <- as.integer(1:nrow(d))
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_part <- c(rice="grain", maize="grain", "asparagus bean"="fruit")[d$crop]
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$currency <- "PHP"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
