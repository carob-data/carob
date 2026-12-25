# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seeding_type: "dry" or "wet"; whether direct seeded rice was sown on dry or on puddled soil
# land_type: position of the field in the landscape

carob_script <- function(path) {

"
Economics of Direct Seeding in Northeast Thailand

The objective of the study is to conduct an economic assessment of direct seeding practices in Khon Kaen, northeast Thailand. Specifically, the study aims to compare the economics of direct seeding methods with transplanting methods in rainfed and irrigated environments. It also aims to identify factors that determine adoption of alternative methods of rice establishment.
"

issues <- "
	The tambon 'Non Tong' is taken to be Non Thong and 'Sinemoon' to be Sai Mun; the names were not checked against GADM.
	Coordinates are approximate, for the tambon and not for the village.
	Two source codes for seed and two codes for tenure have no clear description; they are NA.
"

notes <- "
	Farm survey in 1999 about rice establishment in the wet season of 1998 and the dry season of 1998-1999.
	One record for each household, plot, season and crop. Areas are in rai (0.16 ha), also in FormB, where the header says ha.
	Perennial crops and cassava were entered for each season of the same plot. They have one record, without a season.
	Other crops than rice without a harvest, such as young rubber and eucalyptus trees, were removed. One record without a crop was also removed.
	Yield is NA for rice without a harvest or below 100 kg/ha, and for a soybean yield of 9375 kg/ha.
	Tomato and cucumber harvests of less than 200 kg/ha, sold for 800 baht/kg or more, are seed.
	Maize that was harvested within three months in the dry season is taken to be harvested as green ears.
	The season of other crops planted from May to September is wet, also if they were entered under the dry season (3 records).
	Dates were given as week of the month. For transplanted rice the date is the transplanting date; planting_date is estimated from the age of the seedlings.
	The harvest date is NA for a rice field with a harvest four weeks after planting.
	Seed rates of 750 kg/ha or more (2 records) were set to NA.
	Inputs, labour and costs were only recorded for rice, for 242 of the fields.
	Fertilizer used in the seedbed is not included. The polymer fertilizer has an unknown content, so that N, P and K are NA.
	Labour is in person-days of 8 hours, and includes hired, family and exchange labour for all activities.
	labour_cost is for hired labour only. equipment_cost includes tractors, threshers and fuel.
	The herbicide 'Hectazone' could not be identified. Fungicides were not specified. Rat poison is not included.
	A field is irrigated if a source of irrigation water was used for rice, or else if the irrigated area is not smaller than the field.
	farmland is the sum of all plots in the land holdings table.
	NOT PROCESSED: migration, history of crop establishment since 1996, income, and the opinions of farmers in FormC.
"

	uri <- "doi:10.7910/DVN/26171"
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
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "FormA.xls"]
	f2 <- ff[basename(ff) == "FormB.XLS"]
	r1 <- carobiner::read.excel(f1, sheet="LandUse", skip=7)
	r2 <- carobiner::read.excel(f1, sheet="Village")
	r3 <- carobiner::read.excel(f1, sheet="HHInfo", skip=6)
	r4 <- carobiner::read.excel(f1, sheet="LandHold", skip=5)
	sheets <- c("Seedbed", "Plow", "Harrow", "OtherLP", "Cropest", "Fert", "Insect", "Fungi", "Weed", "Irrig", "Harvest")
	r5 <- lapply(sheets, \(s) carobiner::read.excel(f2, sheet=s, skip=ifelse(s == "Cropest", 9, 8)))
	names(r5) <- sheets

	ha <- 0.16
	# weeks are numbered from January 1998, with four weeks in each month
	month <- function(w) {
		m <- floor((w - 1) / 4)
		ifelse(is.na(w), NA, sprintf("%d-%02d", as.integer(1998 + m %/% 12), as.integer(m %% 12 + 1)))
	}

	## land use; three crops for each subplot
	crops <- c("rice", "rice", "sugarcane", "cassava", "groundnut", "soybean", "maize", "sesame", "mango;tamarind",
		"banana", "rubber", "tomato", "melon", NA, "mushrooms", "cucumber", "forage crop", "mulberry", "eucalyptus",
		"lemon", "cabbage", "pomelo", "areca nut", "vegetable")
	parts <- c("grain", "grain", "stems", "roots", "pod", "seed", "grain", "seed", "fruit", "fruit", "latex", "fruit", "fruit", NA, NA, "fruit",
		"aboveground biomass", "leaves", "wood", "fruit", "leaves", "fruit", "fruit", NA)
	varieties <- c("KDML", "Local Mali", "Chai Nat 1", "Chai Nat 6", "Suphan Buri 60", "Suphan Buri 90", "Tor Chor Dor", "Daeng", NA, NA, "RD6", "RD8", "Mali light")
	k <- c("Grp", "Farmer", "Parcel", "Plot", "Subplot")
	d <- lapply(1:3, \(i) {
		x <- r1[, paste0(c("Area", "Crop", "CEDate", "HarDate", "Prod", "Price", "Variety", "NPlow", "NHarrow", "CE"), i) |> sub(pattern="Area1", replacement="Areal")]
		names(x) <- c("area", "code", "planted", "harvested", "production", "crop_price", "vcode", "plow", "harrow", "method")
		data.frame(r1[k], Season = c(1, 2, 2)[i], slot = i, x)
	})
	d <- do.call(rbind, d)
	d$crop <- crops[d$code]
	d <- d[!is.na(d$crop), ]
	d <- d[d$crop == "rice" | (!is.na(d$production) & d$production > 0), ]
	d$season <- c("wet", "dry")[d$Season]
	i <- d$code %in% c(3, 4, 9, 10, 11, 17:20, 22, 23)
	d$season[d$crop != "rice" & ((d$planted - 1) %% 48) %in% 16:35] <- "wet"
	d$season[i] <- NA
	d$planted[i] <- NA
	d <- d[order(d$slot), ]
	d <- d[!(i[order(d$slot)] & duplicated(d[c(k, "code")])), ]

	d$yield_part <- parts[d$code]
	d$yield_part[d$crop %in% c("tomato", "cucumber") & d$crop_price >= 800] <- "seed"
	d$yield_part[d$crop == "maize" & (d$harvested - d$planted) <= 12] <- "cob"
	d$yield <- d$production / (d$area * ha)
	d$yield[d$crop == "rice" & d$yield < 100] <- NA
	d$yield[d$crop == "soybean" & d$yield > 6000] <- NA
	d$harvested[d$crop == "rice" & (d$harvested - d$planted) < 8] <- NA

	## inputs for rice, by season and subplot
	kk <- c("Season", k)
	x <- r5$Seedbed
	y <- r5$Cropest
	inp <- merge(
		data.frame(x[kk], farea = x$Area * ha, seed_bed = x$VarAmt11, source_bed = x$VarSrc12, cost_bed = x$VarCos13),
		data.frame(y[kk], transplanting_days = y$SeedAge, seed_field = y$VarAmt11, source_field = y$VarSrc12, cost_field = y$VarCos13), by=kk)
	inp$seed_rate <- ifelse(is.na(inp$seed_field), inp$seed_bed, inp$seed_field) / inp$farea
	inp$seed_rate[inp$seed_rate > 500] <- NA
	inp$seed_cost <- ifelse(is.na(inp$seed_field), inp$cost_bed, inp$cost_field) / inp$farea
	inp$seed_cost[inp$seed_cost == 0] <- NA
	inp$seed_source <- c("own", "market", NA, NA)[ifelse(is.na(inp$seed_field), inp$source_bed, inp$source_field)]

	# fertilizer; code 9 is an unknown polymer
	x <- r5$Fert
	grade <- data.frame(
		type = 1:13,
		fertilizer_type = c("NP", "NPK", "NPK", "urea", "NPK", "NPK", "NP", "NPK", "unknown", "unknown", "NPK", "NPK", "NP"),
		N = c(16, 16, 16, 46, 15, 12, 12, 16, NA, 20, 16, 18, 16) / 100,
		P = c(20, 16, 8, 0, 15, 3, 36, 6, NA, 0, 3, 12, 16) / 229,
		K = c(0, 8, 8, 0, 15, 6, 0, 3, NA, 0, 2, 6, 0) / 120.51
	)
	fert <- lapply(1:3, \(i) data.frame(x[kk], type = x[[paste0("FType", i)]], amount = x[[paste0("FAmt", i)]] / (x$Area * ha), cost = x[[paste0("FCost", i)]] / (x$Area * ha)))
	fert <- merge(do.call(rbind, fert), grade, by="type")
	fsum <- aggregate(data.frame(N_fertilizer=fert$amount*fert$N, P_fertilizer=fert$amount*fert$P, K_fertilizer=fert$amount*fert$K,
		fertilizer_amount=fert$amount, fertilizer_cost=fert$cost), fert[kk], sum)
	ftype <- aggregate(fert["fertilizer_type"], fert[kk], \(x) paste(sort(unique(x)), collapse=";"))
	fert <- merge(data.frame(x[kk], fertilizer_times = as.integer(rowSums(x[c("Basal", "Topdress")], na.rm=TRUE)),
		OM_used = !is.na(x$ManAmt), OM_amount = ifelse(is.na(x$ManAmt), 0, x$ManAmt / (x$Area * ha))), merge(fsum, ftype, by=kk), by=kk, all.x=TRUE)
	fert$OM_type <- ifelse(fert$OM_used, "animal dung", "none")
	fert$fertilizer_used <- !is.na(fert$fertilizer_type)
	fert$fertilizer_type[!fert$fertilizer_used] <- "none"
	fert[!fert$fertilizer_used, c("fertilizer_times", "N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_amount", "fertilizer_cost")] <- 0

	# pesticides
	x <- r5$Weed
	herb <- c("unknown", "paraquat dichloride", "oxadiazon", "pretilachlor", "glyphosate", "glyphosate", "unknown", "glyphosate", "unknown", "unknown", "unknown")
	v <- data.frame(herb[x$HeType1], herb[x$HeType2], herb[x$HeType3])
	weed <- data.frame(x[kk],
		weeding_times = ifelse(is.na(x$HandWeed) & is.na(x$HWFHrs), 0, ifelse(x$HandWeed > 10, NA, x$HandWeed)),
		herbicide_used = !is.na(x$HeType1),
		herbicide_product = ifelse(is.na(x$HeType1), "none", apply(v, 1, \(i) paste(sort(unique(i)), collapse=";"))),
		herbicide_cost = rowSums(x[c("HeCost1", "HeCost2", "HeCost3")], na.rm=TRUE) / (x$Area * ha),
		weeding_labour = rowSums(x[c("HWHHrs", "HWFHrs", "HWXHrs")], na.rm=TRUE) / 8 / (x$Area * ha)
	)
	x <- r5$Insect
	# 4 and 7 are rat poison
	insect <- c("carbofuran", "lambda-cyhalothrin", "monocrotophos", NA, "unknown", "methyl parathion", NA, "unknown", "unknown", "unknown", "unknown")
	v <- cbind(insect[x$IType1], insect[x$IType2], insect[x$IType3])
	bug <- data.frame(x[kk],
		insecticide_used = rowSums(!is.na(v)) > 0,
		insecticide_product = apply(v, 1, \(i) paste(sort(unique(i)), collapse=";")),
		insecticide_cost = rowSums(ifelse(is.na(v), 0, as.matrix(x[c("ICost1", "ICost2", "ICost3")])), na.rm=TRUE) / (x$Area * ha),
		fungicide_used = !is.na(r5$Fungi$Dtype[match(do.call(paste, x[kk]), do.call(paste, r5$Fungi[kk]))])
	)
	bug$insecticide_product[!bug$insecticide_used] <- "none"
	bug$fungicide_product <- ifelse(bug$fungicide_used, "unknown", "none")

	# hours of hired (H), family (F) and exchange (X) labour, and costs, of all activities
	total <- \(x, pattern) rowSums(x[grep(pattern, names(x))], na.rm=TRUE)
	labour <- lapply(r5, \(x) data.frame(x[kk],
		labour = total(x, "[HFX]Hrs[123]?$") / 8,
		labour_cost = total(x, "(HCost|OLPCost[123]|PHACost[123])$"),
		equipment_cost = total(x, "([24]TCost|[24]TFuel|ThreCost|CHThCost)$")))
	labour <- do.call(rbind, labour)
	labour <- aggregate(labour[c("labour", "labour_cost", "equipment_cost")], labour[kk], sum)

	x <- r5$Plow
	traction <- data.frame(x[kk], land_prep_traction = ifelse(is.na(x$P2TOwn), ifelse(is.na(x$P4TOwn), NA, "4 wheel tractor"),
		ifelse(is.na(x$P4TOwn), "2 wheel tractor", "2 wheel tractor;4 wheel tractor")))
	x <- r5$Irrig
	irri <- data.frame(x[kk], source = x$IrrSrc, irrigation_cost = rowSums(x[c("IrrCost", "IrrFuel")], na.rm=TRUE) / (x$Area * ha))
	x <- r5$Harvest
	harv <- data.frame(x[kk], harvest_method = ifelse(is.na(x$CHThCost), "manual", "combine harvester"))
	for (x in list(fert, weed, bug, labour, traction, irri, harv)) {
		inp <- merge(inp, x, by=kk, all.x=TRUE)
	}
	v <- c("labour", "labour_cost", "equipment_cost")
	inp[v] <- inp[v] / inp$farea
	d$ricekey <- ifelse(d$crop == "rice", 0, d$slot)
	inp$ricekey <- 0
	d <- merge(d, inp, by=c(kk, "ricekey"), all.x=TRUE)

	## land holdings; some plots were split into subplots
	land <- data.frame(
		r4[k[1:4]],
		sub = r4$SubPlot,
		land_type = c("lower paddy", "upper paddy", "upland")[r4$Topog],
		soil_texture = c("sandy loam", "sand", "clay", NA, "clay loam", "clay")[r4$Soil],
		soil_type = c(NA, NA, NA, "gravel", NA, "clay with gravel")[r4$Soil],
		land_tenure = c("own", "own", "own", "own", "own", "rented", "mortgaged", NA, NA)[r4$Tenure],
		irrsource = r4$IrrSrc,
		irrshare = r4$AreaIrr / r4$Area
	)
	d <- merge(d, land[is.na(land$sub), names(land) != "sub"], by=k[1:4], all.x=TRUE)
	x <- merge(d[c(k, "slot")], land[!is.na(land$sub), ], by.x=k, by.y=c(k[1:4], "sub"))
	i <- match(do.call(paste, x[c(k, "slot")]), do.call(paste, d[c(k, "slot")]))
	d[i, names(land)[-(1:5)]] <- x[names(land)[-(1:5)]]

	# rice: 1 gravity, 2 pump, 3 artesian well, 4 rain. Other: 0 rain, 1 gravity, 2 pump, 3 pond, 4 rain and pond, 5 gravity and pond, 6 pump and pond
	d$irrigated <- ifelse(is.na(d$source), ifelse(d$irrshare == 0, FALSE, ifelse(d$irrshare >= 1, TRUE, NA)), d$source < 4)
	v <- c("canal", "unknown", "pond", "pond", "canal;pond", "pond", "unknown")[ifelse(d$irrsource %in% 0, NA, d$irrsource)]
	d$irrigation_source <- ifelse(is.na(d$source), v, c("canal", "unknown", "groundwater", "none")[d$source])
	d$irrigation_source[!d$irrigated] <- "none"
	d$irrigation_source[is.na(d$irrigated)] <- NA
	d$irrigation_lifting <- c("gravity", "motorized pump", NA, NA)[d$source]

	## households
	head <- r3[r3$Relation %in% 0, ]
	head <- data.frame(Farmer = head$Farmer, age = head$Age, sex = c("male", "female")[head$Sex], education_years = head$Educ)
	size <- aggregate(data.frame(hh_size = r3$Member), r3["Farmer"], length)
	farm <- aggregate(data.frame(farmland = r4$Area * ha), r4["Farmer"], sum)
	villages <- data.frame(
		Village = 1:6,
		location = c("Ban Pumoonlbao mu.4", "Ban Pumoonlbao mu.16", "Ban Nongkaunchang mu.6", "Ban Nongkaunchang mu.17",
			"Ban Sinemoon mu.1", "Ban Sinemoon mu.2"),
		adm3 = rep(c("Non Thong", "Sai Mun"), c(4, 2)),
		adm2 = rep(c("Nong Ruea", "Nam Phong"), c(4, 2)),
		latitude = rep(c(16.495, 16.705), c(4, 2)),
		longitude = rep(c(102.435, 102.855), c(4, 2))
	)
	for (x in list(head, size, farm, r2[c("Farmer", "Village")])) {
		d <- merge(d, x, by="Farmer", all.x=TRUE)
	}
	d <- merge(d, villages, by="Village", all.x=TRUE)

	d$fertilizer_times <- as.integer(d$fertilizer_times)
	d$weeding_times <- as.integer(d$weeding_times)
	rice <- d$crop == "rice"
	trans <- rice & d$method %in% 1
	d <- data.frame(
		trial_id = paste(d$Grp, d$Farmer, sep="-"),
		hhid = paste(d$Grp, d$Farmer, sep="-"),
		country = "Thailand",
		adm1 = "Khon Kaen",
		d[c("adm2", "adm3", "location", "longitude", "latitude")],
		geo_from_source = FALSE,
		geo_source = "LLM memory",
		geo_uncertainty = 5000,
		on_farm = TRUE,
		is_survey = TRUE,
		field_id = paste(d$Parcel, d$Plot, d$Subplot, sep="-"),
		field_size = d$area * ha,
		d[c("crop", "season", "yield_part", "yield")],
		yield_isfresh = TRUE,
		variety = ifelse(rice, varieties[d$vcode], NA),
		variety_traits = c("glutinous", "non-glutinous")[ifelse(rice, d$code, NA)],
		planting_date = ifelse(trans, ifelse(is.na(d$transplanting_days), "1998", month(d$planted - round(d$transplanting_days / 7.5))), month(d$planted)),
		transplanting_date = ifelse(trans, month(d$planted), NA),
		transplanting_days = ifelse(trans, d$transplanting_days, NA),
		harvest_date = month(d$harvested),
		planting_method = c("transplanting", "direct seeding", "direct seeding")[d$method],
		seeding_type = c(NA, "dry", "wet")[d$method],
		land_prep_times = as.integer(ifelse(is.na(d$plow) & is.na(d$harrow), NA, rowSums(d[c("plow", "harrow")], na.rm=TRUE))),
		crop_price = ifelse(d$crop_price == 0, NA, d$crop_price),
		currency = "THB",
		d[c("land_prep_traction", "seed_rate", "seed_source", "seed_cost", "fertilizer_used", "fertilizer_type", "fertilizer_times", "fertilizer_amount", "fertilizer_cost",
			"N_fertilizer", "P_fertilizer", "K_fertilizer", "OM_used", "OM_type", "OM_amount", "weeding_times", "weeding_labour",
			"herbicide_used", "herbicide_product", "herbicide_cost", "insecticide_used", "insecticide_product", "insecticide_cost", "fungicide_used", "fungicide_product",
			"irrigated", "irrigation_source", "irrigation_lifting", "irrigation_cost", "harvest_method", "labour", "labour_cost", "equipment_cost",
			"land_type", "soil_texture", "soil_type", "land_tenure", "farmland", "age", "sex", "education_years", "hh_size")]
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
