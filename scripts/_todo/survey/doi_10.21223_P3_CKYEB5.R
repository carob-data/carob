# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# fungicide_product: propineb

carob_script <- function(path) {

"
Dataset for: Impact of Certified Seed Potato on Farm Household Welfare — Kisima Farm Study, Kenya 2013/2014

This dataset contains primary survey data collected as part of a study on the impact of certified potato seed produced and distributed by Kisima Farm on farm household welfare in Kenya. Household-level survey: 408 farm households were interviewed. Data collection covers the agricultural seasons 2013-2014.
"

	issues <- "
	The codebook only gives the names of varieties 1 to 7; the others (34% of the records) only have a variety_code.
	The weight of units 9 to 14 of the harvest is not in the codebook; yield is NA for these.
"

	notes <- "
	Survey of 408 households in 2014 about potato in the long rains of 2013 and the short rains of 2013/14.
	Farmers that bought certified seed from Kisima Farm (167) are compared with those that did not (241).
	Each record is a plot with a potato variety in a season.
	The harvest, seed and fertilizer were given in bags of known weight (50, 90, 100, 110, 120, 130, 150, 160, or 180 kg).
	If an amount was shared with other plots of the household in the same season it is NA for all these plots.
	Harvests that were reported with two units were added.
	Yields above 60 t/ha and seed rates above 10 t/ha are NA.
	Active ingredients of the common pesticides were assigned from the brand names; the other brands are unknown.
	Education is assumed to be in years.
	NOT PROCESSED: labour (hours and payments are mixed), costs, foliar feed, transactions, assets, livestock, income, credit, information.
	NOT PROCESSED: opinions about varieties, food security, second respondent (part two), village questionnaire.
"

	uri <- "doi:10.21223/P3/CKYEB5"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "household survey; buyers of certified seed and other farmers",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 70
	)

	## the data are in a tar file
	f <- ff[basename(ff) == "Data_Dictionary_Kisima_Household-v1.xlsx"]
	ex <- file.path(tempdir(), "doi_10.21223_P3_CKYEB5")
	dir.create(ex, FALSE, TRUE)
	utils::untar(file.path(dirname(f), "kisima_data.tar-1.gz"), exdir=ex)

	## N/A, can't remember, missing. -66 (shared with the other plots) is used below
	nas <- c("-99", "-88", "-77", "-99.0")
	r0 <- carobiner::read.excel(file.path(ex, "Part 0 Interview and Farmer Identification.xlsx"), na=nas)
	r1 <- carobiner::read.excel(file.path(ex, "Part 1.0 Farmer and site identification_anonymized.xlsx"), na=nas)
	r2 <- carobiner::read.excel(file.path(ex, "Part 2.0 Household composition_anonymized.xlsx"), na=nas)
	r4 <- carobiner::read.excel(file.path(ex, "Part 4.0 Land holding (acres) during seasons.xlsx"), na=nas)
	r6 <- carobiner::read.excel(file.path(ex, "Part 6.0 Non-labor input use in potato 2013~2014.xlsx"), na=nas)
	r7 <- carobiner::read.excel(file.path(ex, "Part 7 Household used pesticides in 2013~2014.xlsx"), na=nas)
	r10 <- carobiner::read.excel(file.path(ex, "Part 10.0 Production and utilization the potato harvested in 2013~2014.xlsx"), na=nas)
	r11 <- carobiner::read.excel(file.path(ex, "Part 11.0  Transaction characteristics and costs in 2013~2014.xlsx"), na=nas)

	acre <- 0.4046863

	## SPSS date: seconds since 1582-10-14
	hh <- data.frame(
		qnno = r0$qnno,
		date = as.character(as.Date(r0$dateintr / 86400, origin="1582-10-14")),
		adm2 = gsub("central", "Central", gsub("east", "East", r0$district))
	)
	hh1 <- data.frame(
		qnno = r1$qnno,
		adm3 = r1$sublocation,
		location = r1$village,
		treatment = ifelse(r1$Treatment == 1, "bought certified seed from Kisima Farm", "never bought seed from Kisima Farm")
	)
	hh <- merge(hh, hh1, by="qnno", all.x=TRUE)
	size <- aggregate(cbind(hh_size = memid) ~ qnno, data=r2, FUN=length)
	head <- data.frame(
		qnno = r2$qnno,
		sex = c("female", "male")[match(r2$gender, 0:1)],
		age_group = r2$age,
		education_years = r2$education
	)[r2$relhead %in% 1, ]
	head <- head[!duplicated(head$qnno), ]
	hh <- merge(hh, size, by="qnno", all.x=TRUE)
	hh <- merge(hh, head, by="qnno", all.x=TRUE)
	land <- data.frame(
		qnno = r4$qnno,
		farmland_owned = (r4$cult_longrain + r4$fallow_longrain) * acre
	)[r4$landtype %in% 6, ]
	hh <- merge(hh, land[!duplicated(land$qnno), ], by="qnno", all.x=TRUE)

	r6 <- r6[!is.na(r6$plotcode), ]
	p <- data.frame(
		r6[c("qnno", "plotcode", "season", "potatovar")],
		field_size = r6$plotsize * acre,
		soil_quality = c("good", "average", "poor")[r6$soilfert],
		seed_source = c("own", "other farmer", "farmer group", "local market", "Kisima Farm", "NGO")[r6$sourcseed],
		irrigated = r6$irrigate == 1,
		OM_used = r6$farmureqty != 0,
		seed = r6$seedqty * c("1"=1, "2"=50, "3"=110, "4"=100, "5"=90, "6"=120, "7"=25)[r6$seedunit],
		## 90 kg bags and tonnes; the other units are wheelbarrows, carts and trucks
		OM = r6$farmureqty * c("1"=90, "6"=1000)[as.character(r6$farmunit)],
		type1 = gsub(":", ".", sub("^NPK ", "", gsub(" ", "", r6$fertype1))),
		type2 = gsub(":", ".", sub("^NPK ", "", gsub(" ", "", r6$fertype2))),
		fert1 = r6$fert1qty * c("1"=1, "2"=50, "3"=25, "4"=10, "50 kg bag"=50)[r6$fertprice1unit],
		fert2 = r6$fert2qty * c("1"=1, "2"=50, "3"=25, "4"=10, "10 Kg bag"=10, "KG"=1)[r6$fertprice2unit]
	)
	p$OM[!p$OM_used] <- 0
	p$fert1[p$type1 == "0"] <- 0
	p$fert2[p$type2 == "0"] <- 0

	## the amounts that were shared between plots (-66)
	hs <- paste(r6$qnno, r6$season)
	p$seed[hs %in% hs[r6$seedqty %in% -66]] <- NA
	p$OM[hs %in% hs[r6$farmureqty %in% -66]] <- NA
	p$fert1[hs %in% hs[r6$fert1qty %in% -66]] <- NA
	p$fert2[hs %in% hs[r6$fert2qty %in% -66]] <- NA
	p$field_size[hs %in% hs[r6$plotsize %in% -66]] <- NA

	products <- data.frame(
		type = c("0", "DAP", "CAN", "Urea", "17.17.0", "17.17.17", "NPK17.17.17", "20.20.20", "23.23.0", "NPK23.23.0", "NPK17.17.0", "23.23.23", "NPK23.23.23"),
		fertilizer = c("none", "DAP", "CAN", "urea", "NP", "NPK", "NPK", "NPK", "NP", "NP", "NP", "NPK", "NPK"),
		N = c(0, 18, 26, 46, 17, 17, 17, 20, 23, 23, 17, 23, 23),
		P = c(0, 46, 0, 0, 17, 17, 17, 20, 23, 23, 17, 23, 23) / 2.29,
		K = c(0, 0, 0, 0, 0, 17, 17, 20, 0, 0, 0, 23, 23) / 1.2051
	)
	i <- match(p$type1, products$type)
	j <- match(p$type2, products$type)
	## no second product was reported
	j[is.na(p$type2)] <- 1
	p$fert2[is.na(p$type2)] <- 0
	p$N_fertilizer <- (p$fert1 * products$N[i] + p$fert2 * products$N[j]) / 100
	p$P_fertilizer <- (p$fert1 * products$P[i] + p$fert2 * products$P[j]) / 100
	p$K_fertilizer <- (p$fert1 * products$K[i] + p$fert2 * products$K[j]) / 100
	p$fertilizer_amount <- p$fert1 + p$fert2
	f1 <- ifelse(is.na(p$type1), NA, ifelse(is.na(i), "unknown", products$fertilizer[i]))
	f2 <- ifelse(is.na(j), "unknown", products$fertilizer[j])
	p$fertilizer_type <- ifelse(is.na(f1) | f2 == "none" | f1 == f2, f1, ifelse(f1 == "none", f2, paste(f1, f2, sep=";")))

	## the season is in the code of the plot
	r7 <- r7[!is.na(r7$plotcode), ]
	insecticides <- c(Duduthrin="lambda-cyhalothrin", Karate="lambda-cyhalothrin", Bestox="alpha-cypermethrin", Bulldock="beta-cyfluthrin", "Bulldock S"="beta-cyfluthrin", bulldog="beta-cyfluthrin",
		Actara="thiamethoxam", Decis="deltamethrin", Danadim="dimethoate", Danadium="dimethoate", Dimethate="dimethoate", Dimethiate="dimethoate", Dimethoate="dimethoate", "0"="none")
	fungicides <- c("Dithane M45"="mancozeb", "Dithane M4"="mancozeb", Oshothane="mancozeb", Oshothan="mancozeb", Ridomil="mancozeb;metalaxyl", Victory="mancozeb;metalaxyl",
		Milraz="propineb;cymoxanil", Daconil="chlorothalonil", "0"="none")
	a <- insecticides[r7$insecticide1]
	a[is.na(a) & !is.na(r7$insecticide1)] <- "unknown"
	b <- fungicides[r7$fungicide1]
	b[is.na(b) & !is.na(r7$fungicide1)] <- "unknown"
	pest <- data.frame(
		qnno = r7$qnno,
		plotcode = substr(r7$plotcode, 1, 1),
		season = c(SR=1, LR=2)[substr(r7$plotcode, 2, 3)],
		insecticide_used = r7$insecticide1 != "0",
		insecticide_product = unname(a),
		fungicide_used = r7$fungicide1 != "0",
		fungicide_product = unname(b)
	)
	## only plots with a single entry can be linked
	key <- paste(pest$qnno, pest$plotcode, pest$season)
	pest <- pest[!(key %in% key[duplicated(key)]) & !is.na(pest$season), ]

	## kg for each of the units that are explained in the codebook
	bags <- c(1, 50, 110, 130, 150, 160, 180, 100)
	r10 <- r10[!is.na(r10$plotcode), ]
	h <- r10[c("qnno", "plotcode", "season", "potatovar")]
	h$harvest <- r10$productqty * bags[r10$productunit]
	h$sold <- ifelse(r10$saleswarety == 0, 0, r10$saleswarety * bags[r10$unitsales])
	hs <- paste(r10$qnno, r10$season)
	h$harvest[hs %in% hs[r10$productqty %in% -66]] <- NA
	h$sold[hs %in% hs[r10$saleswarety %in% -66]] <- NA
	h <- aggregate(h[c("harvest", "sold")], h[c("qnno", "plotcode", "season", "potatovar")], sum)

	price <- r11[c("qnno", "plotcode", "season", "potatovar")]
	price$crop_price <- r11$averageprice / bags[r11$qtyunit]
	price <- price[!is.na(price$crop_price) & price$crop_price < 100, ]
	price <- aggregate(price["crop_price"], price[c("qnno", "plotcode", "season", "potatovar")], mean)

	d <- merge(p, h, by=c("qnno", "plotcode", "season", "potatovar"), all.x=TRUE)
	d <- merge(d, price, by=c("qnno", "plotcode", "season", "potatovar"), all.x=TRUE)
	d <- merge(d, pest, by=c("qnno", "plotcode", "season"), all.x=TRUE)
	d <- merge(d, hh, by="qnno", all.x=TRUE)

	d$yield <- d$harvest / d$field_size
	d$yield[d$yield > 60000 | d$yield == 0] <- NA
	d$percentage_sold <- 100 * d$sold / d$harvest
	d$percentage_sold[d$percentage_sold > 100] <- NA
	d$seed_rate <- d$seed / d$field_size
	d$seed_rate[d$seed_rate > 10000 | d$seed_rate == 0] <- NA
	d$OM_amount <- d$OM / d$field_size
	v <- c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_amount")
	d[v] <- d[v] / d$field_size
	d[d$fertilizer_amount %in% d$fertilizer_amount[which(d$fertilizer_amount > 4000)], v] <- NA

	d$hhid <- as.character(d$qnno)
	d$plot_id <- d$plotcode
	d$variety <- c("Sherehekea", "Kenya Mpya", "Asante", "Tigoni White", "Tigoni Red", "Thima Thuti", "Kaumbere")[d$potatovar]
	d$variety_code <- as.character(d$potatovar)
	d$planting_date <- "2013"
	d$season <- c("short rains", "long rains")[d$season]
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$currency <- "KES"
	d$country <- "Kenya"
	d$adm1 <- ifelse(d$adm2 == "Laikipia East", "Laikipia", "Meru")
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	geo <- data.frame(
		adm2 = c("Buuri", "Igembe Central", "Igembe South", "Imenti Central", "Laikipia East", "Meru Central", "Meru South", "Tigania East", "Timau"),
		latitude = c(0.1333, 0.2500, 0.2167, 0.0333, 0.0167, 0.0463, -0.3333, 0.1667, 0.0833),
		longitude = c(37.5500, 37.9000, 37.9333, 37.6500, 37.0728, 37.6559, 37.6500, 37.8167, 37.2333)
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000
	d$geo_source <- "LLM memory"

	drop <- c("qnno", "plotcode", "potatovar", "seed", "OM", "type1", "type2", "fert1", "fert2", "harvest", "sold")
	d <- d[!(names(d) %in% drop)]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
