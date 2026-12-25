# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# herbicide_product: ametryn
# insecticide_product: profenofos

carob_script <- function(path) {

"
Tanzania Rice Socio Economic Survey

To investigate the determinants of technology adoption in rice cultivation by focusing on the role of credit in selected Tanzania households.
"

issues <- "
	The questionnaire is not in the dataset. The meaning of the columns was derived from the code sheet and by comparing the tables.
	It is assumed that animals and tractors have codes 1 and 3 for the type of power, and that code 2 is a power tiller.
	The grade of most NPK fertilizer (code 3) is not given; N, P and K are NA for these plots.
	Interview dates in January and February 2009 are assumed to be from 2010, because the harvest of 2009 is reported.
	The yields of 2004 to 2008 were recalled by the farmers in 2009.
"

notes <- "
	Survey of 760 rice farmers in 76 villages of three regions of Tanzania (Morogoro, Mbeya and Shinyanga).
	There are three groups of records. The first is the main rice plot (plot_id 1) in the wet season of 2009, with inputs, labour and dates (hh5 tables).
	The second is the area and harvest of the same plot in the wet seasons of 2004 to 2008 (hh5_18), in the same unit as in 2009.
	The third is the other plots and crops in the wet season of 2009 (hh3_1) and the dry season of 2008 (hh3_3).
	The unit and season were checked against the total rice harvest of the household (hh6_1).
	Yield is the reported production / cultivated area. Areas are in acres. Production is in bags or tins with a reported weight in kg.
	A harvest of 0 has yield NA, because no cause was given. Rice yields below 100 kg/ha are NA as well.
	Varieties are for the whole plot. If more than one was grown they are separated by ';'.
	Coordinates are the median by village of the GPS positions of the plot corners (hh5_1_2, in 0.00001 degrees).
	planting_date is the sowing date in the nursery for transplanted rice. The year is 2008 for September to December, otherwise 2009.
	harvest_date is only a year if there is no date or if it does not match the planting date.
	Labour is in person-days (persons x days x hours / 8), including children and bird scaring.
	labour_cost and weeding_labour_cost are for contracted labour, without meals. equipment_cost is for hired tractors, animals and transport.
	Labour above 1000 person-days/ha is NA.
	These costs are NA if there was hired work with an unknown cost.
	crop_price for the main plot is the mean price of the sales by the household from May to August 2009.
	Fertilizer sold as 1 kg at a price of a bag is taken as one bag (50 kg). Prices above 3000 per kg are taken as the total cost.
	Yields above 14000 kg/ha for cereals, 5000 kg/ha for legumes and oil crops and 60000 kg/ha for other crops are NA.
	NOT PROCESSED: dry season of 2009 (hh3_2, 24 records, season not certain), use of chemicals in the nursery (hh5_4), plot characteristics (hh2_2).
	NOT PROCESSED: seed source, plant spacing and other columns with codes that are not in the code sheet.
	NOT PROCESSED: livestock, assets, credit, income, training and the village tables.
"

	uri <- "doi:10.7910/DVN/26293"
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

	f0 <- ff[basename(ff) == "hh0.xlsx"]
	f1 <- ff[basename(ff) == "hh1_demograhic.xlsx"]
	f2 <- ff[basename(ff) == "hh2_2_cleaned.xlsx"]
	f31 <- ff[basename(ff) == "hh3_1_cleaned.xlsx"]
	f33 <- ff[basename(ff) == "hh3_3.xlsx"]
	f51 <- ff[basename(ff) == "hh5_1_1_cleaned.xlsx"]
	fgps <- ff[basename(ff) == "hh5_1_2.xlsx"]
	f52 <- ff[basename(ff) == "hh5_2_cleaned.xlsx"]
	f53 <- ff[basename(ff) == "hh5_3.xlsx"]
	f55 <- ff[basename(ff) == "hh5_5_cleaned.xlsx"]
	f56 <- ff[basename(ff) == "hh5_6_cleaned.xlsx"]
	f57 <- ff[basename(ff) == "hh5_7_cleaned.xlsx"]
	f58 <- ff[basename(ff) == "hh5_8_cleaned.xlsx"]
	f59 <- ff[basename(ff) == "hh5_9_cleaned.xlsx"]
	f510 <- ff[basename(ff) == "hh5_10_cleaned.xlsx"]
	f511 <- ff[basename(ff) == "hh5_11_cleaned.xlsx"]
	f512 <- ff[basename(ff) == "hh5_12_cleaned.xlsx"]
	f513 <- ff[basename(ff) == "hh5_13_cleaned.xlsx"]
	f514 <- ff[basename(ff) == "hh5_14.xlsx"]
	f516 <- ff[basename(ff) == "hh5_16_cleaned.xlsx"]
	f517 <- ff[basename(ff) == "hh5_17_cleaned.xlsx"]
	f518 <- ff[basename(ff) == "hh5_18_cleaned.xlsx"]
	f61 <- ff[basename(ff) == "hh6_1_cleaned.xlsx"]

	r0 <- carobiner::read.excel(f0)
	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2)
	r31 <- carobiner::read.excel(f31)
	r33 <- carobiner::read.excel(f33)
	r51 <- carobiner::read.excel(f51)
	rgps <- carobiner::read.excel(fgps)
	r52 <- carobiner::read.excel(f52)
	r53 <- carobiner::read.excel(f53)
	r55 <- carobiner::read.excel(f55)
	r56 <- carobiner::read.excel(f56)
	r57 <- carobiner::read.excel(f57)
	r58 <- carobiner::read.excel(f58)
	r59 <- carobiner::read.excel(f59)
	r510 <- carobiner::read.excel(f510)
	r511 <- carobiner::read.excel(f511)
	r512 <- carobiner::read.excel(f512)
	r513 <- carobiner::read.excel(f513)
	r514 <- carobiner::read.excel(f514)
	r516 <- carobiner::read.excel(f516)
	r517 <- carobiner::read.excel(f517)
	r518 <- carobiner::read.excel(f518)
	r61 <- carobiner::read.excel(f61)

	acre <- 0.4046863

	# Code_sheet_Final.doc
	regions <- c("1"="Morogoro", "2"="Mbeya", "3"="Shinyanga")
	districts <- c("101"="Kilombero", "102"="Mvomero", "201"="Kyela", "202"="Mbarali", "301"="Shinyanga Rural", "302"="Kahama")
	wards <- c("Lumemo", "Mchombe", "Idete", "Utengule", "Chisano", "Chita", "Mchombe", "Kiberege", "Kisawasawa", "Mkula", "Mvomero", "Hembeti", "Sungaji", "Kanga", "Mtibwa",
		"Ipande", "Mwaya", "Makwale", "Kyela", "Lusongo", "Ikama", "Kasujumele", "Ipinde", "Bujonde", "Ikolo", "Ngana", "Utengule Usangu", "Igurusi", "Mahongole", "Ruiwa", "Mapogolo", "Mapogolo", "Rujewa", "Ubaruku", "Madibira", "Madibira",
		"Mwamala", "Itwangi", "Usanda", "Pandagichiza", "Iselamagazi", "Lyabukande", "Salawe", "Mwakitolyo", "Solwa", "Usule", "Tinde", "Chela", "Busangi", "Ukune", "Bulige", "Ngaya", "Kinaga", "Isagehe", "Kilago", "Kisuke", "Chona", "Lunguya", "Idahina", "Segese", "Mhongolo", "Igwamanoni", "Kinamapula", "Ulowa", "Bugarama", "Ntobo")
	names(wards) <- c(101:115, 201:221, 301:330)
	villages <- c("Michenga", "Njage", "Idete", "Miwangani", "Mpanga", "Chisano", "Mguglwe", "Merera", "Ikule", "Mkasu", "Kisawasawa", "Mkula", "Katurukila",
		"Wami Luhindo", "Hembeti", "Dihombo", "Mkindo", "Mbogo", "Mziha", "Kanga", "Dihinnda", "Lukenge", "Komtonga", "Lungo",
		"Mbula", "Kapamisya", "Mahenge", "Itunge", "Lukama", "Mpunguti", "Kilwa", "Mabunga", "Itope", "Muungano", "Ngana",
		"Luhanga", "Chamoto", "Ilongo", "Wimba Mahango", "Itamba", "Ukwavila", "Igomelo", "Ibohora", "Mapogolo", "Mahango Madibira",
		"Bunonga", "Nyida", "Manyada", "Mwamadilanha", "Mwambasha", "Zobogo", "Ihugi", "Songambele", "Mawemilu", "Mwakatola", "Masekelo",
		"Welezo", "Chela", "Busangi", "Igunda", "Bulige", "Ngaya", "Ubilimbi", "Kishima", "Wame", "Nyamilangano", "Chona", "Lunguya", "Idahina", "Malito", "Nyashimbi", "Iramba", "Kinamapula", "Kangeme", "Bugarama", "Ntobo-A")
	names(villages) <- c(101:124, 201:221, 301:331)
	varieties <- c("Saro5", "IR54", "IR64", "Line88", "TXD85", "Mwangaza", "Klalu", "Others", "Affa Mwanza", "Supa",
		"Supa India/Kilombero/Farmer's India", "Fayarangi", "Zambia", "Kehogo/Kahogo/Mwasungo", "Todogoso", "Wahiwahi", "Supa Zanzibar", "Supa Mbeya", "Supa Shinyanga", "Mwangulu",
		"Supa Masungo", "Rangimbili", "Faya", "Misi", "Morogoro", "Ngome", "Supa Kabangara", "Kalamata/Malamata", "Mabeyenge", "China",
		"Katani", "Kalolo", "Gamti", "Bisholi", "Zaire", "Sogaatibilaga maguta", "Serena", "Mabungo", "Matela", "Nzugimlole",
		"Moshi", "Lugata", "Mwanamwala", "Umano", "Dakawa", "Malomo ga mbiti", "Malomo ga mhuli", "Mavi ya kuku", "Haraka", "Migiha",
		"Mbegubora", "Tuliani", "Maimai", "Bumanha", "Kula na bwana", "Kisegese", "Pawaga", "Kaling'anaula", "Usiniguse", "Udongo wa Songea",
		"Kifuke", "Hodihodi", "India rangi", "Chachacha", "Kavanga", "Bendera", "Jaribu", "Limota", "Rufiji", "Kalimawangu",
		"Belenge", "Mwarabu", "Mwanza", "Ruvu", "Mixed", "Mbawambili", "Supa white", "Moshi wa taa", "TXD88", "Domo la fisi",
		"Supa Malolo", "Shingo ya mwali", "Kizurizuri", "Pamba nyeupe", "Chuba", "Taiwan", "Mchuzi wa jogoo", "Mtunguja", "Supa pamba", "India mpauko",
		"India ya rangi mkia", "Suba mati", "Mwendambio", "Mahiya", "Pijo", "SARO1", "URO", "Fayadume", "SR54", "Mkia wa mbuzi")

	improved <- c(1:7, 9, 45, 51, 67, 79, 86, 96)

	crops <- data.frame(
		code = c(110:121, 220:223, 330:333, 440:443, 445, 551, 554:556, 559:566, 568, 664:668, 670:672, 770:772, 880, 1001:1004,
			5, 101, 102, 200, 212, 356, 654, 710, 2201, 8801),
		crop = c("common bean", "cowpea", "pea", "groundnut", "soybean", "mung bean", "pigeon pea", "green bean", "crotalaria", NA, "bambara groundnut", "chickpea",
			"maize", "millet", "sorghum", "wheat", "cassava", "potato", "sweetpotato", "yam", "cocoa", "coffee", "cotton", "sugarcane", "tobacco",
			"cabbage", "chili pepper", "cucumber", "eggplant", "vegetable", "okra", "onion", "pepper", "pumpkin", "spinach", "squash", "tomato", "amaranth",
			"mango", "orange", "papaya", "passion fruit", "pineapple", "watermelon", "coconut", "lime", "banana", "banana", "banana", "rice", "sesame", "sunflower", "cashew", "oil palm",
			"maize", "chickpea", "sunflower", "maize", "chickpea", "sweetpotato", "spinach", "banana", "maize", "rice")
	)

	## main rice plot, wet season 2009
	d1 <- data.frame(
		hhid = as.character(r51$hhid),
		area = ifelse(r51$q514 > 0, r51$q514 * acre, NA),
		irrigated = c(TRUE, FALSE, NA)[match(r51$q518, c(1, 2, 9))]
	)
	harv <- data.frame(
		hhid = as.character(r518$hhid),
		cf = ifelse(r518$q5182cf > 0, r518$q5182cf, NA),
		qty = ifelse(r518$q5182qty > 0, r518$q5182qty, NA),
		hday = r518$q5181dd,
		hmonth = r518$q5181mm
	)
	# the weight of a bag in 2008
	cf08 <- data.frame(hhid = as.character(r61$hhid), cf08 = ifelse(r61$q611cf > 0 & r61$q611cf <= 200, r61$q611cf, NA))
	harv <- merge(harv, cf08, by="hhid", all.x=TRUE)
	harv$cf <- ifelse(is.na(harv$cf), harv$cf08, harv$cf)
	harv$production <- harv$qty * harv$cf
	# day and month switched
	i <- which(harv$hmonth > 12 & harv$hday %in% 1:12)
	harv[i, c("hday", "hmonth")] <- harv[i, c("hmonth", "hday")]

	## the same plot in 2004 to 2008
	irr <- d1[, c("hhid", "irrigated")]
	d1 <- merge(d1, harv, by="hhid", all.x=TRUE)
	d1 <- d1[!is.na(d1$area), ]
	d1$harvest_date <- "2009"

	d2 <- lapply(c("08", "07", "06", "05", "04"), \(y) {
		data.frame(
			hhid = as.character(r518$hhid),
			area = r518[[paste0("q5185ws", y)]] * acre,
			qty = r518[[paste0("q5185hws", y)]],
			harvest_date = paste0("20", y)
		)
	})
	d2 <- do.call(rbind, d2)
	d2 <- d2[which(d2$area > 0 & d2$qty > 0), ]
	d2 <- merge(d2, harv[, c("hhid", "cf")], by="hhid", all.x=TRUE)
	d2$production <- d2$qty * d2$cf
	d2$qty <- d2$cf <- NULL
	d2 <- d2[!is.na(d2$production), ]
	d2 <- merge(d2, irr, by="hhid", all.x=TRUE)

	## planting
	plt <- data.frame(
		hhid = as.character(r52$hhid),
		planting_method = c("transplanting", "direct seeding", "direct seeding;transplanting")[match(r52$ce01, 1:3)],
		day = ifelse(r52$ce01 == 1, r52$ce04dd, r52$ce03dd),
		month = ifelse(r52$ce01 == 1, r52$ce04mm, r52$ce03mm),
		tday = r52$ce05dd,
		tmonth = r52$ce05mm
	)
	i <- which(plt$tmonth > 12 & plt$tday %in% 1:12)
	plt[i, c("tday", "tmonth")] <- plt[i, c("tmonth", "tday")]
	plt$planting_date <- ifelse(plt$month %in% 1:12 & plt$day %in% 1:31,
		sprintf("%d-%02d-%02d", ifelse(plt$month >= 9, 2008L, 2009L), as.integer(plt$month), as.integer(plt$day)), NA)
	plt$transplanting_date <- ifelse(plt$tmonth %in% 1:12 & plt$tday %in% 1:31,
		sprintf("%d-%02d-%02d", ifelse(plt$tmonth >= 9, 2008L, 2009L), as.integer(plt$tmonth), as.integer(plt$tday)), NA)
	# days that do not exist (e.g. 31 November)
	plt$planting_date[is.na(as.Date(plt$planting_date, format="%Y-%m-%d"))] <- NA
	plt$transplanting_date[is.na(as.Date(plt$transplanting_date, format="%Y-%m-%d"))] <- NA
	days <- as.integer(as.Date(plt$transplanting_date) - as.Date(plt$planting_date))
	plt$transplanting_date[which(days < 7 | days > 90)] <- NA
	d1 <- merge(d1, plt[, c("hhid", "planting_method", "planting_date", "transplanting_date")], by="hhid", all.x=TRUE)

	hdate <- ifelse(d1$hmonth %in% 1:12 & d1$hday %in% 1:31, sprintf("2009-%02d-%02d", as.integer(d1$hmonth), as.integer(d1$hday)), NA)
	hdate[is.na(as.Date(hdate, format="%Y-%m-%d"))] <- NA
	days <- as.integer(as.Date(hdate) - as.Date(d1$planting_date))
	ok <- !is.na(hdate) & ((is.na(days) & d1$hmonth %in% 4:10) | (days >= 80 & days <= 300) %in% TRUE)
	d1$harvest_date[ok] <- hdate[ok]

	## seed and varieties
	s <- r53[which(r53$s03 > 0 & r53$s04 > 0), ]
	s$variety <- varieties[s$s03]
	i <- which(s$s03 == 8)
	s$variety[i] <- trimws(s$s02[i])
	s$variety[s$variety %in% c("-9", "Others", "Mixed")] <- NA
	s$variety_type <- ifelse(is.na(s$variety), NA, ifelse(s$s03 %in% improved, "improved", "landrace"))
	s$seed <- ifelse(s$s08amt > 0 & s$s08conv > 0, s$s08amt * s$s08conv, NA)
	s$hhid <- as.character(s$hhid)
	v <- unique(s[!is.na(s$variety), c("hhid", "variety")])
	v <- aggregate(variety ~ hhid, v, \(x) paste(x, collapse="; "))
	vt <- unique(s[!is.na(s$variety), c("hhid", "variety_type")])
	vt <- aggregate(variety_type ~ hhid, vt, \(x) paste(sort(x), collapse=";"))
	seed <- aggregate(seed ~ hhid, s, sum, na.action=na.pass)
	d1 <- merge(d1, v, by="hhid", all.x=TRUE)
	d1 <- merge(d1, vt, by="hhid", all.x=TRUE)
	d1 <- merge(d1, seed, by="hhid", all.x=TRUE)
	d1$seed_rate <- d1$seed / d1$area

	## mineral fertilizer
	ferts <- data.frame(
		cf03 = c(2, 3, 4, 5, 7, 8, 9),
		fertilizer_type = c("NPK", "NPK", "urea", "DAP", "CAN", "DAS", "Minjingu"),
		N = c(12, NA, 46, 18, 26, 21, 0),
		P = c(10.5, NA, 0, 20.1, 0, 0, 12.7),
		K = c(10, NA, 0, 0, 0, 0, 0)
	)
	fert <- merge(r57[!is.na(r57$cf03), ], ferts, by="cf03")
	foliar <- grepl("boost|busta", fert$cf02, ignore.case=TRUE)
	fert$fertilizer_type[foliar] <- "foliar"
	fert[foliar, c("N", "P", "K")] <- 0
	fert$kg <- fert$cf04qty * fert$cf04cf
	fert$kg[fert$cf04unit == 1 & fert$cf04qty == 1 & fert$cf05 >= 20000] <- 50
	fert$fertilizer_cost <- ifelse(fert$cf04unit == 1 & fert$cf05 > 3000, fert$cf05, fert$cf04qty * fert$cf05)
	fert$N_fertilizer <- fert$kg * fert$N / 100
	fert$P_fertilizer <- fert$kg * fert$P / 100
	fert$K_fertilizer <- fert$kg * fert$K / 100
	fert$hhid <- as.character(fert$hhid)
	ftype <- aggregate(fertilizer_type ~ hhid, fert, \(x) paste(unique(x), collapse=";"))
	fert <- aggregate(fert[, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost")], fert["hhid"], sum)
	fert <- merge(ftype, fert, by="hhid")
	d1 <- merge(d1, fert, by="hhid", all.x=TRUE)
	nofert <- d1$hhid %in% r57$hhid[which(r57$cf01 == 2.1 & r57$q571 == 2)] & is.na(d1$fertilizer_type)
	d1$fertilizer_used <- ifelse(!is.na(d1$fertilizer_type), TRUE, ifelse(nofert, FALSE, NA))
	d1$fertilizer_type[nofert] <- "none"
	d1[nofert, c("N_fertilizer", "P_fertilizer", "K_fertilizer")] <- 0

	## organic fertilizer
	om <- r58[which(r58$q58 == 1 & r58$of03qty > 0), ]
	om <- data.frame(hhid = as.character(om$hhid), OM_used = TRUE, OM_amount = om$of03qty * om$of03cf)
	d1 <- merge(d1, om, by="hhid", all.x=TRUE)
	noom <- d1$hhid %in% r58$hhid[which(r58$of01 == 3.1 & r58$q58 == 2)] & is.na(d1$OM_used)
	d1$OM_used[noom] <- FALSE
	d1$OM_amount[noom] <- 0

	## pesticides
	pest <- r510[which(r510$i03 %in% 1:2), ]
	pest$product <- "unknown"
	pest$product[grepl("2.*4.*D", pest$i02, ignore.case=TRUE)] <- "2,4-D"
	pest$product[grepl("ametr|ameth", pest$i02, ignore.case=TRUE)] <- "ametryn"
	pest$product[grepl("round", pest$i02, ignore.case=TRUE)] <- "glyphosate"
	pest$product[grepl("stomp", pest$i02, ignore.case=TRUE)] <- "pendimethalin"
	pest$product[grepl("durs|dusb", pest$i02, ignore.case=TRUE)] <- "chlorpyrifos"
	pest$product[grepl("karate", pest$i02, ignore.case=TRUE)] <- "lambda-cyhalothrin"
	pest$product[grepl("selecron", pest$i02, ignore.case=TRUE)] <- "profenofos"
	pest$product[grepl("thionex", pest$i02, ignore.case=TRUE)] <- "endosulfan"
	pest$cost <- ifelse(pest$i04qty > 0 & pest$i05 > 0, pest$i04qty * pest$i05, NA)
	pest$hhid <- as.character(pest$hhid)
	h <- pest[pest$i03 == 1, ]
	herb <- merge(aggregate(product ~ hhid, h, \(x) paste(unique(x), collapse=";")), aggregate(cost ~ hhid, h, sum, na.action=na.pass), by="hhid")
	names(herb) <- c("hhid", "herbicide_product", "herbicide_cost")
	h <- pest[pest$i03 == 2, ]
	ins <- merge(aggregate(product ~ hhid, h, \(x) paste(unique(x), collapse=";")), aggregate(cost ~ hhid, h, sum, na.action=na.pass), by="hhid")
	names(ins) <- c("hhid", "insecticide_product", "insecticide_cost")
	d1 <- merge(d1, herb, by="hhid", all.x=TRUE)
	d1 <- merge(d1, ins, by="hhid", all.x=TRUE)
	nopest <- d1$hhid %in% r510$hhid[which(r510$i01 == 4.1 & r510$q5101 == 2)]
	known <- nopest | d1$hhid %in% pest$hhid
	d1$herbicide_used <- ifelse(!is.na(d1$herbicide_product), TRUE, ifelse(known, FALSE, NA))
	d1$insecticide_used <- ifelse(!is.na(d1$insecticide_product), TRUE, ifelse(known, FALSE, NA))

	## labour. Each table has the same columns, with a different prefix
	labtabs <- list(q56l=r56, q59l=r59, q511l=r511, q512l=r512, q513l=r513, q514l=r514, q517l=r517)
	lab <- lapply(names(labtabs), \(p) {
		x <- labtabs[[p]]
		n <- as.matrix(x[, paste0(p, c("04mnum", "04wnum", "04cnum"))])
		dd <- as.matrix(x[, paste0(p, c("04mday", "04wday", "04cday"))])
		hh <- as.matrix(x[, paste0(p, c("04mhrs", "04whrs", "04chrs"))])
		n[which(n < 0)] <- 0
		dd[which(dd < 0)] <- 0
		hh[which(hh < 0)] <- 0
		hh[which(hh > 16)] <- NA
		pd <- n * dd * hh / 8
		pd[which(n == 0)] <- 0
		cost <- x[[paste0(p, "07cost")]] * x[[paste0(p, "07num")]]
		cost[which(x[[paste0(p, "07cost")]] < 0 | x[[paste0(p, "07num")]] < 0)] <- NA
		hired <- x[[paste0(p, "05")]] %in% 1:2 | (cost > 0) %in% TRUE
		none <- rowSums(!is.na(n)) == 0
		data.frame(hhid = as.character(x$hhid), table = p,
			labour = ifelse(none, 0, rowSums(pd)),
			cost = ifelse(hired, cost, 0))
	})
	lab <- do.call(rbind, lab)
	lab$fertilizer_labour <- ifelse(lab$table == "q59l", lab$labour, 0)
	lab$weeding_labour <- ifelse(lab$table == "q513l", lab$labour, 0)
	lab$weeding_labour_cost <- ifelse(lab$table == "q513l", lab$cost, 0)
	lab$labour_cost <- lab$cost
	lab <- aggregate(lab[, c("labour", "fertilizer_labour", "weeding_labour", "labour_cost", "weeding_labour_cost")], lab["hhid"], sum)
	d1 <- merge(d1, lab, by="hhid", all.x=TRUE)

	## animals and machines for land preparation, harvest and transport
	e1 <- r55[which(r55$q55ma04 > 0), ]
	e2 <- r516[which(r516$q516ma04 > 0), ]
	trac <- data.frame(hhid = as.character(e1$hhid), land_prep_traction = c("animal", "power tiller", "tractor")[match(e1$q55ma03, 1:3)])
	trac <- unique(trac[!is.na(trac$land_prep_traction), ])
	trac <- aggregate(land_prep_traction ~ hhid, trac, \(x) paste(sort(x), collapse=";"))
	d1 <- merge(d1, trac, by="hhid", all.x=TRUE)
	manual <- is.na(d1$land_prep_traction) & d1$hhid %in% r55$hhid[which(r55$q551 == 2)]
	d1$land_prep_traction[manual] <- "manual"
	equip <- data.frame(
		hhid = as.character(c(e1$hhid, e2$hhid)),
		how = c(e1$q55ma05, e2$q516ma05),
		cost = c(e1$q55ma08cost, e2$q516ma08cost),
		num = c(e1$q55ma08no, e2$q516ma08no)
	)
	equip$cost[which(equip$cost < 0 | equip$num < 0)] <- NA
	# own equipment has no contract
	equip$equipment_cost <- ifelse(equip$how %in% 1:2 & is.na(equip$num), 0, equip$cost * equip$num)
	equip <- aggregate(equipment_cost ~ hhid, equip, sum, na.action=na.pass)
	d1 <- merge(d1, equip, by="hhid", all.x=TRUE)
	d1$equipment_cost[manual & is.na(d1$equipment_cost) & !(d1$hhid %in% e2$hhid)] <- 0

	## inputs per ha
	v <- c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost", "OM_amount", "herbicide_cost", "insecticide_cost",
		"labour", "fertilizer_labour", "weeding_labour", "labour_cost", "weeding_labour_cost", "equipment_cost")
	d1[, v] <- d1[, v] / d1$area
	d1[which(d1$labour > 1000), c("labour", "fertilizer_labour", "weeding_labour")] <- NA

	## price of the paddy sold from May to August 2009
	k <- sprintf("%02d", 14:17)
	sale <- data.frame(
		hhid = rep(as.character(r61$hhid), 4),
		qty = unlist(r61[, paste0("q61tr201_", k)]),
		cf = unlist(r61[, paste0("q61tr203_", k)]),
		type = unlist(r61[, paste0("q61tr204_", k)]),
		price = unlist(r61[, paste0("q61tr205_", k)])
	)
	sale <- sale[which(sale$qty > 0 & sale$cf >= 10 & sale$cf <= 200 & sale$type == 1 & sale$price > 0), ]
	sale$crop_price <- sale$price / sale$cf
	sale <- sale[sale$crop_price >= 100 & sale$crop_price <= 1500, ]
	sale <- aggregate(crop_price ~ hhid, sale, mean)
	d1 <- merge(d1, sale, by="hhid", all.x=TRUE)

	d1 <- d1[, !(names(d1) %in% c("cf", "cf08", "qty", "hday", "hmonth", "seed"))]
	d12 <- carobiner::bindr(d1, d2)
	d12$plot_id <- "1"
	d12$season <- "wet"
	d12$crop <- "rice"

	## other plots and crops
	k <- c("pid", "lid", "cname", "cid", "ci1", "ci2", "ci9", "ci10", "ci11", "ci14")
	x1 <- r31[, c("hhid", paste0("q31", k))]
	x2 <- r33[, c("hhid", paste0("q33", k))]
	names(x1) <- names(x2) <- c("hhid", k)
	x1$harvest_date <- "2009"
	x1$season <- "wet"
	x2$harvest_date <- "2008"
	x2$season <- "dry"
	# the main rice plot is already included
	x1 <- x1[!(x1$pid %in% 1 & x1$cid %in% 880), ]
	x <- rbind(x1, x2)
	x <- x[!is.na(x$cname) & x$cname != "-9", ]
	x <- merge(x, crops, by.x="cid", by.y="code", all.x=TRUE)
	x$crop[which(x$cid == 556 & grepl("onion", x$cname))] <- "onion"
	x$crop[which(x$cid == 556 & grepl("tomato", x$cname))] <- "tomato"
	x$crop[which(x$cid == 556 & grepl("vegetable", x$cname))] <- "vegetable"
	x$crop[which(x$cid == 770 & grepl("beans", x$cname, ignore.case=TRUE))] <- "common bean"
	x$crop[which(x$cid == 770 & grepl("cocoa", x$cname, ignore.case=TRUE))] <- "cocoa"
	i <- is.na(x$crop)
	x$crop[i & grepl("palm", x$cname, ignore.case=TRUE)] <- "oil palm"
	x$crop[i & grepl("cowpea", x$cname, ignore.case=TRUE)] <- "cowpea"
	x$crop[i & grepl("sugar", x$cname, ignore.case=TRUE)] <- "sugarcane"
	x$crop[i & grepl("chick", x$cname, ignore.case=TRUE)] <- "chickpea"
	x$crop[i & grepl("groundnut", x$cname, ignore.case=TRUE)] <- "groundnut"
	x$crop[i & grepl("cassava", x$cname, ignore.case=TRUE)] <- "cassava"
	x <- x[!is.na(x$crop), ]
	good <- x$ci9 > 0 & x$ci11 > 0 & x$ci11 <= 200
	d3 <- data.frame(
		hhid = as.character(x$hhid),
		plot_id = ifelse(x$pid %in% 1:10, as.character(x$pid), NA),
		season = x$season,
		harvest_date = x$harvest_date,
		crop = x$crop,
		area = ifelse(x$ci1 > 0, x$ci1 * acre, NA),
		intercropped = c(FALSE, TRUE)[match(x$ci2, 1:2)],
		production = ifelse(good %in% TRUE, x$ci9 * x$ci11, NA),
		crop_price = ifelse(x$ci14 > 0 & x$ci11 > 0 & x$ci11 <= 200, x$ci14 / x$ci11, NA)
	)
	d3$crop_price[which(d3$crop_price < 50 | d3$crop_price > 5000)] <- NA

	d <- carobiner::bindr(d12, d3)

	d$yield <- d$production / d$area
	cereal <- d$crop %in% c("rice", "maize", "sorghum", "millet", "wheat")
	pulse <- d$crop %in% c("common bean", "cowpea", "pea", "groundnut", "soybean", "mung bean", "pigeon pea", "chickpea", "bambara groundnut", "sesame", "sunflower", "cashew", "cocoa", "coffee", "cotton")
	d$yield[which(d$yield > ifelse(cereal, 14000, ifelse(pulse, 5000, 60000)))] <- NA
	# far too low for rice
	d$yield[which(d$crop == "rice" & d$yield > 0 & d$yield < 100)] <- NA
	parts <- data.frame(
		crop = c("groundnut", "bambara groundnut", "cassava", "potato", "sweetpotato", "yam", "sugarcane", "cotton", "cabbage", "amaranth", "spinach", "onion", "tobacco",
			"tomato", "cucumber", "okra", "eggplant", "chili pepper", "pepper", "pumpkin", "squash", "mango", "orange", "papaya", "passion fruit", "pineapple", "watermelon", "coconut", "lime", "banana", "oil palm", "vegetable"),
		yield_part = c("pod", "pod", "roots", "tubers", "roots", "tubers", "stems", "bolls", rep("leaves", 3), "bulbs", "leaves", rep("fruit", 18), NA)
	)
	d <- merge(d, parts, by="crop", all.x=TRUE)
	d$yield_part[d$crop %in% c("rice", "maize", "sorghum", "millet", "wheat")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "cowpea", "pea", "soybean", "mung bean", "pigeon pea", "chickpea", "sesame", "sunflower", "cashew", "cocoa", "coffee")] <- "seed"
	names(d)[names(d) == "area"] <- "field_size"
	d$production <- NULL

	## households
	hh <- data.frame(
		hhid = as.character(r0$hhid),
		region = r0$region, district = r0$district, ward = r0$ward, village = r0$village,
		day = r0$qdint, month = r0$qmint
	)
	hh$adm1 <- unname(regions[as.character(hh$region)])
	hh$adm2 <- unname(districts[as.character(hh$district)])
	hh$adm3 <- unname(wards[as.character(hh$ward)])
	hh$location <- unname(villages[as.character(hh$village)])
	hh$interview_date <- ifelse(hh$day %in% 1:31, sprintf("%d-%02d-%02d", ifelse(hh$month < 3, 2010L, 2009L), as.integer(hh$month), as.integer(hh$day)), NA)
	hh$interview_date[is.na(as.Date(hh$interview_date, format="%Y-%m-%d"))] <- NA

	# positions of the plot corners
	gps <- data.frame(
		village = rep(rgps$village, 2),
		latitude = -c(rgps$q5114, rgps$q5116) / 100000,
		longitude = c(rgps$q5115, rgps$q5117) / 100000
	)
	gps <- gps[which(gps$latitude > -12 & gps$latitude < -1 & gps$longitude > 30 & gps$longitude < 40), ]
	gps <- aggregate(cbind(latitude, longitude) ~ village, gps, median)
	gps$latitude <- round(gps$latitude, 3)
	gps$longitude <- round(gps$longitude, 3)
	hh <- merge(hh, gps, by="village", all.x=TRUE)
	hh <- hh[, c("hhid", "adm1", "adm2", "adm3", "location", "latitude", "longitude", "interview_date")]

	demo <- data.frame(
		hhid = as.character(r1$hhid),
		hh_size = r1$hhsize,
		age = r1$headage,
		sex = ifelse(r1$fhead == 1, "female", "male"),
		education_years = r1$eduhead
	)
	land <- unique(r2[r2$pc0 > 0, c("hhid", "pid", "pc0")])
	land <- aggregate(pc0 ~ hhid, land, sum)
	land <- data.frame(hhid = as.character(land$hhid), farmland = land$pc0 * acre)

	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d <- merge(d, demo, by="hhid", all.x=TRUE)
	d <- merge(d, land, by="hhid", all.x=TRUE)

	# a few plots were entered twice
	d <- unique(d)
	d <- d[order(d$hhid, d$harvest_date, d$plot_id, d$crop), ]
	d$country <- "Tanzania"
	d$currency <- "TZS"
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 5000
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
