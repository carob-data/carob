# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seeding_type: "dry" or "wet"; whether direct seeded rice was sown on dry or on puddled soil
# land_type: lowland, medium or upland
# land_rent: rent of the land, for one ha and one year
# crop_amount_consumed: amount of the harvest kept for food (kg)
# crop_amount_labour: amount of the harvest used as payment (kg)

## NEW VALUES
# insecticide: dimehypo, thiodicarb
# fungicide: isoprothiolane, propineb

carob_script <- function(path) {

"
A Baseline Study of Autonomous Adaptation Against Drought Among Indonesian Rice Farmers, CURE

This study in general aims to look at the impacts of drought on rice production, assess risk/vulnerability, and determine adaptation strategies of rice farming households for better targeting of planned adaptation strategies. The emphasis would be on the possibility of rice varietal introduction as a planned adaptive strategy. It is guided by the following research questions:  1.	Is drought a hazard farmer's face in the study areas?  2.	What are the possible impacts of drought in the selected study areas? 3.	What factors determine household choice of adaptive and coping mechanisms during drought episodes? 4.	How is household vulnerability to drought impacts using the concept of Vulnerability to Expected Poverty (VEP) measured? 5.	What household characteristics (or types) are most vulnerable to drought impacts? Special reference will be made to gender related issues or aspects. 6.	Does adaptive or coping mechanisms including social networks and the level of social capital, reduce the vulnerability of rice farming households?
"

issues <- "
	The table with the age, sex and education of the household members has household numbers that do not match the other tables; it is not used.
	The season of the other crops than rice is not in the data. Crop codes 18 and 19 are not in the coding manual; these records were removed.
	The households in village Megulung are coded as Pati, but the subdistrict (Sumber) is taken to be in Rembang.
	Drought was only recorded for the household, and not for a season or field.
	Coordinates are approximate, for the subdistrict. Names of subdistricts were not checked against GADM.
"

notes <- "
	Survey of 280 rice farmers in Java (Indramayu, Pati, Rembang) and Lombok, interviewed in 2012.
	One record for each household, plot and season of rice, and one record for each plot with another crop.
	The plot areas of 5 rice plots differ from both the seed and the land tables, which agree with each other; the area of those tables was used.
	The plots of 0.009 ha of household 292 are taken to be 0.09 ha, as in the seed table.
	Yield is NA for a harvest of 0, for rice below 100 or above 14000 kg/ha, and for soybean above 5000 kg/ha.
	Fertilizer, pesticides, labour, machines and irrigation were recorded by household and season. They are averages over all rice plots of the household.
	Prices are in thousand rupiah. A few prices and units of fertilizer were corrected if the price showed that they were wrong.
	NPK without a formula, Mahkota, zinc and liquid fertilizers have an unknown content, so that N, P, K and S are NA.
	Phonska is 15-15-15 with 10% S, Pelangi 20-10-10, Kujang 30-6-8, SP36 36% P2O5 with 5% S, and ZA 21% N with 24% S.
	SP36 has fertilizer_type TSP, as there is no closer term. ZA is ammonium sulfate (DAS).
	Fertilizer rates were set to NA for N above 400, P above 150, K above 200 or S above 120 kg/ha, or for a total above 1500 kg/ha.
	The N, P and K in organic fertilizer are not included.
	Active ingredients of pesticides are from general knowledge of the brand names. Other brands are 'unknown', with the type given in the data.
	Leaf fertilizers and vitamins that were entered as a pesticide are not included.
	Labour is in person-days of 8 hours. It hardly includes the harvest. It is NA if the days or hours of an activity are missing.
	labour_cost is what was paid to hired workers. land_prep_cost is the rent of machines and animals for land preparation.
	The price of rice is only given if it was sold as paddy.
	Planting dates after the interview are NA. Days are not given, as most dates have a standard day.
	Seed rates below 5 or above 200 kg/ha were set to NA.
	NOT PROCESSED: income, assets, consumption, credit, stresses, coping, awareness and decision making.
"

	uri <- "doi:10.7910/DVN/26916"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI; UPLB; ICRR",
		publication = NA,
		project = "CURE",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[grepl("Dataset_DManzanilla", basename(ff))]
	r1 <- carobiner::read.excel(f, sheet="Section 0. Cover sheet")
	r2 <- carobiner::read.excel(f, sheet="Section 2. Landholdings")
	r3 <- carobiner::read.excel(f, sheet="Section 4. Rice crops")
	r4 <- carobiner::read.excel(f, sheet="Section 5. Output and disposal")
	r5 <- carobiner::read.excel(f, sheet="Section 6.1. Seed use")
	r6 <- carobiner::read.excel(f, sheet="Section 6.2. Machine and animal")
	r7 <- carobiner::read.excel(f, sheet="Section 6.3. Chemical and non-c", guess_max=10000)
	# text such as "4 DAY" in columns that are not used
	r8 <- carobiner::read.excel(f, sheet="Section 6.4. Irrigation", col_types="text")
	r9 <- carobiner::read.excel(f, sheet="Section 6.5. Gender division of", guess_max=10000)
	r10 <- carobiner::read.excel(f, sheet="Section 10.1. Non-rice crops", guess_max=10000)

	## rice
	output <- data.frame(
		hhid = r4$hhid,
		ssid = r4$ssid,
		parcel = r4$eparcel,
		plot = r4$eplot,
		output_variety = r4$evariety,
		production = r4$eproduction,
		sold = r4$eqsold,
		milled = r4$emilled,
		price = r4$efgprice,
		crop_amount_consumed = r4$econsumed,
		crop_amount_labour = r4$epayment
	)
	plots <- data.frame(
		hhid = r3$hhid,
		ssid = r3$ssid,
		# the parcels of household 288 were all entered as parcel 1
		parcel = ifelse(r3$hhid == 288, ave(r3$dparcel, r3$hhid, r3$ssid, FUN=seq_along), r3$dparcel),
		plot = r3$dplot,
		variety = r3$dvariety,
		variety_type = c("traditional", "modern")[r3$dvtype],
		method = r3$dmethod,
		area = r3$darea
	)
	plots <- plots[!is.na(plots$area), ]
	seed <- data.frame(
		hhid = r5$hhid,
		ssid = r5$ssid,
		parcel = r5$f1parcel,
		plot = r5$f1plot,
		seed = r5$f1qtyseed,
		seed_source = c("own", "exchange", "market", "neighbour", "government", "private company")[r5$f1source],
		transplanting_days = ifelse(r5$f1seedage < 10, NA, r5$f1seedage),
		planted = ifelse(is.na(r5$f1year) | is.na(r5$f1month) | r5$f1year < 2010, NA, sprintf("%d-%02d", as.integer(r5$f1year), as.integer(r5$f1month)))
	)
	k <- c("hhid", "ssid", "parcel", "plot")
	d <- merge(plots, output, by=k, all=TRUE)
	d <- merge(d, seed, by=k, all.x=TRUE)
	d$variety <- ifelse(is.na(d$variety), d$output_variety, d$variety)
	d <- d[!is.na(d$variety), ]

	# plots without an area, or with another area than in both the seed and the land tables
	i <- paste(d$hhid, d$ssid, d$parcel, d$plot)
	fixes <- c("285 1 1 1"=0.5, "301 1 1 1"=0.0625, "301 2 1 1"=0.0625, "405 1 1 1"=0.4, "426 1 1 2"=0.2, "284 2 3 1"=0.231, "288 1 3 1"=0.16, "288 2 3 1"=0.16)
	d$area[match(names(fixes), i)] <- fixes
	d$area[d$hhid == 292] <- 0.09
	rice_area <- aggregate(d["area"], d[c("hhid", "ssid")], sum)

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield <- d$production / d$area
	d$yield[d$yield < 100 | d$yield > 14000] <- NA
	d$sold[d$sold > d$production] <- NA
	d$price[d$price > 1000 & !is.na(d$price)] <- d$price[d$price > 1000 & !is.na(d$price)] / 1000
	d$crop_price <- ifelse(d$milled == 2 & d$price > 0 & d$price < 6, d$price * 1000, NA)
	d$seed_rate <- d$seed / d$area
	# one amount of seed was given for both plots
	d$seed_rate[d$hhid == 298] <- NA
	d$seed_rate[d$seed_rate < 5 | d$seed_rate > 200] <- NA
	d$transplanting_days[d$method != 1] <- NA

	variety <- gsub("^(IR|INPARI) *([0-9])", "\\1 \\2", trimws(d$variety))
	variety[variety %in% c("MAROKE", "MAUROKE")] <- "MEROKE"
	d$variety <- gsub("\\b([A-Z])([A-Z]{2,})", "\\1\\L\\2", variety, perl=TRUE)

	## fertilizer
	kk <- c("hhid", "ssid")
	inp <- data.frame(
		r7[kk],
		code = r7$f3chemical,
		time = r7$f3appn,
		brand = toupper(trimws(r7$f3brandname)),
		quantity = r7$f3quantity,
		unit = toupper(trimws(r7$f3unit)),
		price = r7$f3price,
		cost = r7$f3cost
	)
	inp <- inp[!is.na(inp$brand) | inp$quantity %in% inp$quantity[inp$quantity > 0], ]
	inp <- inp[!is.na(inp$code), ]
	inp$brand[is.na(inp$brand)] <- "UNKNOWN"
	inp <- merge(inp, rice_area, by=kk)
	inp$brand <- gsub("^UUREA$|^UREAA$|^PUSRI$", "UREA", inp$brand)
	inp$brand <- gsub("^PHNSKA$|^PHOSNKA$|^PONSKA$", "PHONSKA", inp$brand)
	inp$brand <- gsub("^SP 36$|^SP$", "SP36", inp$brand)
	inp$brand <- gsub("^NPK PELANGI$", "PELANGI", inp$brand)

	organic <- grepl("[0O]RGANI|MANURE|KOHE", inp$brand)
	leaf <- grepl("GANDASIL|^PPC|LIQUID FERT|VITAMIN|LEAF|CHEMICAL LEAF", inp$brand)
	grade <- data.frame(
		brand = c("UREA", "ZA", "TSP", "SP36", "KCL", "PHONSKA", "PELANGI", "KUJANG", "NPK"),
		fertilizer_type = c("urea", "DAS", "TSP", "TSP", "KCl", "NPK", "NPK", "NPK", "NPK"),
		N = c(46, 21, 0, 0, 0, 15, 20, 30, NA) / 100,
		P = c(0, 0, 46, 36, 0, 15, 10, 6, NA) / 229,
		K = c(0, 0, 0, 0, 60, 15, 10, 8, NA) / 120.51,
		S = c(0, 24, 0, 5, 0, 10, NA, NA, NA) / 100
	)
	pesticides <- data.frame(
		pattern = c("REGENT|REAGEN", "SPP?ONTAN|DIMOHIPO", "MATADOR", "^DECIS", "[FP]URADAN", "STARBAN|DU?R?U?SBAN|DURBAN|[DT]ARBAN", "[VP]ASTA[CK]", "^P?H?[PVF]ERPATON|PER[VPF]ATON|PREVATON", "VIRTA[CK]O",
				"^Y?AS[OUI]DRIN|GUSADRIN", "APLA?UD|OPLAUD", "ALI[CK]A", "ARI[VP]O", "AKK?ODAN", "MIPCIN", "BPMC|D[RA]+MABAS?|DRAMABE", "[CK]O[MN][PF][IO]DOR", "ACTARA", "MARSHAL|MASSAL", "LARVIN", "[FV]OLIDOR",
			"^S[CK]ORE?$", "FUJ?IWAN", "ANTRA[KC]O", "AMI?E?STR?OTOP", "^HEKSA|^HEXAS", "DEL[SZ][EO]N",
			"^AL[LI][YI]? ?(P|\\+|$)", "INDAMIN|^DMA", "ROUND ?UP", "LOGRAN", "GRAMO", "^GOAL", "SATU?RU?N", "ROSTAR"),
		type = rep(c("insecticide", "fungicide", "herbicide"), c(21, 6, 8)),
		product = c("fipronil", "dimehypo", "lambda-cyhalothrin", "deltamethrin", "carbofuran", "chlorpyrifos", "alpha-cypermethrin", "chlorantraniliprole", "chlorantraniliprole;thiamethoxam",
			"monocrotophos", "buprofezin", "lambda-cyhalothrin;thiamethoxam", "cypermethrin", "endosulfan", "isoprocarb", "fenobucarb", "imidacloprid", "thiamethoxam", "carbosulfan", "thiodicarb", "methyl parathion",
			"difenoconazole", "isoprothiolane", "propineb", "azoxystrobin;difenoconazole", "hexaconazole", "carbendazim;mancozeb",
			"2,4-D;chlorimuron-ethyl;metsulfuron", "2,4-D", "glyphosate", "triasulfuron", "paraquat dichloride", "oxyfluorfen", "thiobencarb", "oxadiazon")
	)
	inp$type <- c(NA, "insecticide", "herbicide", "fungicide", "molluscicide", NA, NA, NA, NA)[inp$code]
	inp$product <- ifelse(is.na(inp$type), NA, "unknown")
	for (i in 1:nrow(pesticides)) {
		j <- grepl(pesticides$pattern[i], inp$brand)
		inp$type[j] <- pesticides$type[i]
		inp$product[j] <- pesticides$product[i]
	}
	inp$type[inp$code == 1 & is.na(inp$type)] <- "fertilizer"
	inp$type[inp$brand %in% grade$brand] <- "fertilizer"
	inp$type[leaf] <- NA
	inp$type[leaf & inp$code == 1] <- "fertilizer"
	inp$type[organic] <- "manure"
	inp$type[grepl("TIKUS", inp$brand)] <- NA

	# amounts per 100 kg (KW). The price shows that household 420 used KW and 488 used kg
	kw <- (inp$unit %in% "KW" & inp$hhid != 488) | inp$hhid == 420 | (inp$hhid == 103 & is.na(inp$unit))
	kg <- inp$unit %in% "KG" | inp$hhid == 488
	inp$amount <- inp$quantity * ifelse(kw, 100, ifelse(kg, 1, NA)) / inp$area
	price <- inp$price / ifelse(kw | inp$hhid == 488, 100, 1)
	price <- ifelse(price > 100, price / 100, ifelse(price >= 13, price / 10, price))
	inp$price <- ifelse(price == 0, NA, price)

	fert <- merge(inp[inp$type %in% "fertilizer", ], grade, by="brand", all.x=TRUE)
	fert$fertilizer_type[is.na(fert$fertilizer_type)] <- "unknown"
	fsum <- aggregate(data.frame(N_fertilizer=fert$amount*fert$N, P_fertilizer=fert$amount*fert$P, K_fertilizer=fert$amount*fert$K, S_fertilizer=fert$amount*fert$S,
		fertilizer_amount=fert$amount, fertilizer_cost=fert$amount*fert$price*1000), fert[kk], sum)
	bad <- (fsum$N_fertilizer > 400 | fsum$P_fertilizer > 150 | fsum$K_fertilizer > 200 | fsum$S_fertilizer > 120) %in% TRUE | fsum$fertilizer_amount %in% fsum$fertilizer_amount[fsum$fertilizer_amount > 1500]
	fsum[bad, -(1:2)] <- NA
	ftype <- aggregate(data.frame(fertilizer_type=fert$fertilizer_type, fertilizer_times=fert$time), fert[kk], \(x) paste(sort(unique(x)), collapse=";"))
	ftype$fertilizer_times <- lengths(strsplit(ftype$fertilizer_times, ";"))
	fert <- merge(fsum, ftype, by=kk)

	manure <- inp[inp$type %in% "manure", ]
	manure$OM_type <- ifelse(grepl("MANURE|KOHE", manure$brand), "animal dung", "unknown")
	om <- merge(aggregate(data.frame(OM_amount=manure$amount), manure[kk], sum), aggregate(manure["OM_type"], manure[kk], \(x) paste(sort(unique(x)), collapse=";")), by=kk)

	hs <- merge(unique(inp[kk]), fert, by=kk, all.x=TRUE)
	hs <- merge(hs, om, by=kk, all.x=TRUE)
	hs$fertilizer_used <- !is.na(hs$fertilizer_type)
	hs$fertilizer_type[!hs$fertilizer_used] <- "none"
	hs[!hs$fertilizer_used, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_amount", "fertilizer_cost", "fertilizer_times")] <- 0
	hs$fertilizer_times <- as.integer(hs$fertilizer_times)
	hs$OM_used <- !is.na(hs$OM_type)
	hs$OM_type[!hs$OM_used] <- "none"
	hs$OM_amount[!hs$OM_used] <- 0

	## pesticides
	for (type in c("herbicide", "insecticide", "fungicide", "molluscicide")) {
		x <- inp[inp$type %in% type, ]
		x <- merge(aggregate(x["product"], x[kk], \(x) paste(sort(unique(unlist(strsplit(x, ";")))), collapse=";")),
			aggregate(data.frame(cost = x$cost * 1000 / x$area), x[kk], sum), by=kk)
		hs <- merge(hs, x, by=kk, all.x=TRUE)
		hs$used <- !is.na(hs$product)
		hs$product[!hs$used] <- "none"
		hs$cost[!hs$used] <- 0
		n <- match(c("used", "product", "cost"), names(hs))
		names(hs)[n] <- paste(type, names(hs)[n], sep="_")
	}

	# 25 kg of two products
	hs$insecticide_cost[hs$hhid == 147] <- NA

	## machines and labour
	prep <- r6[r6$f2activity %in% c("PLOWING", "HARROWING", "ROTAVATING", "LEVELLING", "SEEDBED PREPARATION") & r6$f2power %in% 1:2, ]
	prep <- merge(prep, rice_area, by=kk)
	traction <- aggregate(data.frame(land_prep_traction=c("tractor", "animal")[prep$f2power]), prep[kk], \(x) paste(sort(unique(x)), collapse=";"))
	rent <- prep[!is.na(prep$f2rental) & prep$f2rental > 0, ]
	rent <- aggregate(data.frame(land_prep_cost=rent$f2rental * 1000 / rent$area), rent[kk], sum)

	v <- r9[!is.na(r9$f5nfm), ]
	people <- v[c("f5nfm", "f5nff", "f5nhm", "f5nhf")]
	hours <- v[c("f5dfm", "f5dff", "f5dhm", "f5dhf")] * v[c("f5hdfm", "f5hdff", "f5hdhm", "f5hdhf")]
	hours[people > 0 & hours == 0] <- NA
	labour <- rowSums(people * hours) / 8
	weeding <- v$f5activitycode %in% 33
	labour <- aggregate(data.frame(labour=labour, weeding_labour=ifelse(weeding, labour, 0), labour_cost=v$f5payment*1000), v[kk], sum)
	labour <- merge(labour, rice_area, by=kk)
	labour[3:5] <- labour[3:5] / labour$area
	labour$area <- NULL
	labour$labour[labour$labour == 0] <- NA
	labour$weeding_labour[is.na(labour$labour)] <- NA

	## irrigation; 99 is 'not applicable'
	v <- data.frame(hhid=as.numeric(r8$hhid), ssid=as.numeric(r8$ssid), number=as.integer(r8$f4appn), cost=as.numeric(r8$f4pumpcost), fee=as.numeric(r8$f4waterfee))
	v <- v[v$number %in% 1:12, ]
	v$cost <- rowSums(v[c("cost", "fee")], na.rm=TRUE)
	irri <- merge(aggregate(data.frame(irrigation_number=v$number), v[kk], max), aggregate(data.frame(irrigation_cost=v$cost), v[kk], sum), by=kk)
	irri <- merge(irri, rice_area, by=kk)
	irri$irrigation_cost <- irri$irrigation_cost * 1000 / irri$area
	irri$area <- NULL

	for (x in list(hs, traction, rent, labour, irri)) {
		d <- merge(d, x, by=kk, all.x=TRUE)
	}

	## other crops
	crops <- c("soybean", "mung bean", "vegetable", "watermelon", "maize", "common bean", NA, NA, "tobacco", "spinach", "potato", "water spinach", "cassava", "turmeric", "mango", "banana", "orange", NA, NA)
	parts <- c("seed", "seed", NA, "fruit", "grain", "pod", NA, NA, "leaves", "leaves", "tubers", "leaves", "roots", "rhizome", "fruit", "fruit", "fruit", NA, NA)
	v <- r10[r10$j1crop %in% 1:19 & grepl("kg", tolower(r10$j1unit)), ]
	v$j1areaplanted[v$hhid == 292] <- 0.09
	sales <- ifelse(v$j1sold > 10, v$j1sales / v$j1sold, NA)
	price <- ifelse(is.na(v$j1fgprice) | v$j1fgprice == 0, sales, ifelse(v$j1fgprice >= 1000, v$j1fgprice / 1000, v$j1fgprice))
	other <- data.frame(
		hhid = v$hhid,
		parcel = v$j1parcel,
		plot = v$j1plot,
		crop = crops[v$j1crop],
		yield_part = parts[v$j1crop],
		area = v$j1areaplanted,
		production = v$j1amtprod,
		yield = v$j1amtprod / v$j1areaplanted,
		sold = ifelse(v$j1sold > 10 | v$j1sold == 0, v$j1sold, NA),
		crop_amount_consumed = v$j1food,
		crop_amount_labour = v$j1payment,
		crop_price = ifelse(price >= 0.7 & price <= 20, price * 1000, NA),
		seed_cost = v$j2seedcost * 1000 / v$j1areaplanted,
		fertilizer_cost = v$j2fertilizercost * 1000 / v$j1areaplanted,
		labour_cost = v$j2hiredlabor * 1000 / v$j1areaplanted
	)
	other <- other[!is.na(other$crop) & other$production > 0, ]
	other$yield[other$crop == "soybean" & other$yield > 5000] <- NA
	d <- carobiner::bindr(d, other)

	## land; one plot was split over two rows
	land <- data.frame(
		hhid = r2$hhid,
		parcel = r2$bparcel,
		plot = r2$bplot,
		land_type = c("lowland", "medium", "upland")[r2$bland],
		soil_texture = as.vector(c("1"="clay", "2"="loam", "3"="sand", "4"="silt", "12"="clay loam")[as.character(r2$bsoil)]),
		land_tenure = c("own", "rented", "rented out", "sharecropped", "government", "mortgaged")[r2$btenure],
		land_rent = ifelse(r2$blandrent > 0, r2$blandrent * 1000 / r2$barea, NA),
		watersource = r2$bwsource
	)
	land <- land[!duplicated(land[1:3]), ]
	d <- merge(d, land, by=c("hhid", "parcel", "plot"), all.x=TRUE)

	d$irrigated <- ifelse(!is.na(d$irrigation_number), TRUE, ifelse(d$watersource == 1 & d$crop == "rice", FALSE, NA))
	d$irrigation_source <- ifelse(d$irrigated, c("unknown", "surface water", "canal", "groundwater", "reservoir")[d$watersource], "none")

	## location
	villages <- data.frame(
		village = c(1, 2, 4:7, 9:14),
		location = c("Sumber Mulya", "Kertanegara", "Situraja", "Rambitan", "Sengkol", "Segala Anyar", "Mangkung", "Kletek", "Mantingan Tengah", "Siti Mulyo", "Tondokerto", "Megulung"),
		adm3 = c("Haurgeulis", "Haurgeulis", "Gantar", "Pujut", "Pujut", "Pujut", "Praya Barat", "Pucakwangi", "Jakenan", "Pucakwangi", "Jakenan", "Sumber"),
		adm2 = rep(c("Indramayu", "Lombok Tengah", "Pati", "Rembang"), c(3, 4, 4, 1)),
		adm1 = rep(c("Jawa Barat", "Nusa Tenggara Barat", "Jawa Tengah"), c(3, 4, 5))
	)
	geo <- data.frame(
		adm3 = c("Haurgeulis", "Gantar", "Pujut", "Praya Barat", "Pucakwangi", "Jakenan", "Sumber"),
		latitude = c(-6.45, -6.53, -8.83, -8.76, -6.82, -6.75, -6.80),
		longitude = c(107.94, 107.97, 116.30, 116.22, 111.15, 111.14, 111.27)
	)
	home <- data.frame(hhid = r1$hhid, village = r1$village, interview = sprintf("%d-%02d", as.integer(r1$intyear), as.integer(r1$intmonth)))
	home <- merge(merge(home, villages, by="village"), geo, by="adm3")
	d <- merge(d, home, by="hhid", all.x=TRUE)

	d <- data.frame(
		trial_id = as.character(d$hhid),
		hhid = as.character(d$hhid),
		country = "Indonesia",
		d[c("adm1", "adm2", "adm3", "location", "longitude", "latitude")],
		geo_from_source = FALSE,
		geo_source = "LLM memory",
		geo_uncertainty = 10000,
		on_farm = TRUE,
		is_survey = TRUE,
		field_id = paste(d$parcel, d$plot, sep="-"),
		field_size = d$area,
		season = c("wet", "dry")[d$ssid],
		planting_date = ifelse(d$planted > d$interview, NA, d$planted),
		planting_method = c("transplanting", "direct seeding", "direct seeding", "dibbling")[d$method],
		seeding_type = c(NA, "dry", "wet", NA)[d$method],
		yield_isfresh = TRUE,
		crop_amount_sold = d$sold,
		currency = "IDR",
		d[c("crop", "yield_part", "yield", "crop_price", "crop_amount_consumed", "crop_amount_labour", "variety", "variety_type",
			"seed_rate", "seed_source", "seed_cost", "transplanting_days", "land_prep_traction", "land_prep_cost",
			"fertilizer_used", "fertilizer_type", "fertilizer_times", "fertilizer_amount", "fertilizer_cost", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer",
			"OM_used", "OM_type", "OM_amount", "herbicide_used", "herbicide_product", "herbicide_cost", "insecticide_used", "insecticide_product", "insecticide_cost",
			"fungicide_used", "fungicide_product", "fungicide_cost", "molluscicide_used", "molluscicide_product", "molluscicide_cost",
			"labour", "weeding_labour", "labour_cost", "irrigated", "irrigation_source", "irrigation_number", "irrigation_cost",
			"land_type", "soil_texture", "land_tenure", "land_rent")]
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
