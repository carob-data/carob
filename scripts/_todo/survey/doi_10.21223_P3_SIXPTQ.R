# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# season: belg, meher

carob_script <- function(path) {

"
Dataset for: Tackling Food Insecurity and Malnutrition through Diversification: Exploiting the Potential of Potato and Sweetpotato to Reduce Food Insecurity and Dependence on Cereals in SNNPR and Tigray. Better Potato for a Better Life (BPBL) Baseline Survey

The baseline survey is designed with an aim of determining the level of community involvement in potato and sweetpotato production, consumption and marketing and as a means of improving livelihoods of the communities in SNNPR and Tigray regions. It looks at the general household demographic profile, livelihood, income, production and marketing realities and constraints affecting the potato and sweetpotato yields in the two regions prior to CIPUSAID project intervention. Food insecurity is the major problem of smallholder farmers in many areas of rural Ethiopia. The data is expected to set benchmark values to serve as initial measure to assess the outcomes or impact of the 'Better Potato for a Better Life' project interventions and will be used as a reference by the project and the donor, USAID. The data from the baseline survey will be incorporated directly into the programmatic decision making process to ensure that best strategies are employed during implementation of the project. The baseline survey was conducted from August 2010 to December 2010 in the two project intervention regions namely, Southern Nations, Nationalities and Peoples Region (SNNPR) and Tigray. The survey was carried out in the eleven administrative zones, twenty two woredas (districts) and forty four kebeles/tabias (Peasant Associations-PAs) of these two regions. The first criterion used was potato and sweetpotato potential producing areas as sampling frame. These areas were identified in collaboration with partner institutions Bureau of Agriculture from both regions, GOAL Ethiopia and Vita-RT. Different administrative levels were considered for stratification which included region, zone, woreda and kebele/tabia (the lowest administrative unit). All the woredas in which the project is being implemented in the two regions and the eleven zones were considered during the baseline study. The sample size distribution between the two regions was done proportionally with respect to the potato and sweetpotato production potential across all project intervention woredas and kebeles/tabias. In each of the project kebeles/tabias, twenty four participating farm households were interviewed. These were selected randomly from the list of project participating households if their total number was more than twenty four. In case there were less than twenty four participating farmers in a selected intervention kebele/tabia, all participating  farmers plus additional farmers who were selected to participate the next season were interviewed to meet the total twenty four samples of households. Another nearby kebele/tabia was selected randomly as non-participant from which twelve farmers were  selected randomly for the interview. In case the farmer targeted for an interview was not found at home during the visit, a spouse was recommended to answer on behalf of the farmer. If both of them were not able to be located during the day, additional reserve samples were drawn to meet the required number of households to be interviewed. Data entry and cleaning was done from December 2010 - August 2011 and data analysis and report writing was done September 2011 - December 2011.
"

	issues <- "
	Some Meher harvests may be expected harvests: the survey asked for the current Meher season (2010), and 42% of these records are from interviews in September and October 2010.
	There are no coordinates for Qolla Temben and Endamehoni, and for one fifth of the other households.
"

	notes <- "
	Baseline survey of 732 households in SNNPR and Tigray, Ethiopia, September 2010 to March 2011.
	Each record is a crop on one of the largest plots of the household, in Belg 2010 or Meher 2010.
	Harvests are in quintals (100 kg). Other units (donkey loads, local units) have no weight and yield is NA.
	A few crops shared a plot; their yield is for the area that was reported with the crop.
	Zero harvests, and yields for areas below 0.01 ha, are NA. Yields above 60 t/ha for roots, tubers and vegetables, and above 10 t/ha for grains are NA.
	Variety, planting date, seed and fertilizer are for the largest potato or sweetpotato plot.
	They were linked to the crop record of that season; for potato only if the two areas are the same.
	One timad is 0.25 ha (the reported plot areas confirm that).
	Education is assumed to be in years (the labels in the source are those of the occupation).
	Coordinates of households without GPS data, or more than 0.3 degrees from the woreda, are the median of the woreda.
	NOT PROCESSED: resources, technical assistance, control methods, seed storage, sweetpotato harvest months, food consumption.
"

	uri <- "doi:10.21223/P3/SIXPTQ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; CIAT; GIZ",
		publication = NA,
		project = "Better Potato for a Better Life",
		design = "household survey; participants and non-participants",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 70
	)

	## the missing value codes (99) are defined in the SPSS files, and are read as NA
	ra <- haven::read_sav(ff[basename(ff) == "MODULE A HOUSEHOLD IDENTIFICATION.sav"])
	rb <- haven::read_sav(ff[basename(ff) == "MODULE B HOUSEHOLD COMPOSITION.sav"])
	rbelg <- haven::read_sav(ff[basename(ff) == "MODULE D HOUSEHOLD CROP ACTIVITY BELG SEASON.sav"])
	rmeher <- haven::read_sav(ff[basename(ff) == "MODULE D HOUSEHOLD CROP ACTIVITY MEHER SEASON.sav"])
	rp <- haven::read_sav(ff[basename(ff) == "MODULE F POTATO MANAGEMENT.sav"])
	rs <- haven::read_sav(ff[basename(ff) == "MODULE G SWEETPOTATO MANAGEMENT .sav"])
	ra <- as.data.frame(haven::zap_labels(ra))
	rb <- as.data.frame(haven::zap_labels(rb))
	rbelg <- as.data.frame(haven::zap_labels(rbelg))
	rmeher <- as.data.frame(haven::zap_labels(rmeher))
	rp <- as.data.frame(haven::zap_labels(rp))
	rs <- as.data.frame(haven::zap_labels(rs))

	zones <- c("Sidama", "Gedeo", "Wolayita", "Kembata Tembaro", "Hadiya", "Silte", "Gurage", "Eastern", "Central", "Southern", "Gamo Gofa")
	woredas <- c("Hulla", "Hawassa Zuria", "Bulle", "Sodo Zuria", "Damot Gale", "Damot Woyide", "Doyo Genna", "Kacha Birra", "Misha", "Misrak Badawacho", "Misrak Azernet Berbere",
		"Cheha", "Kilte Awlalo", "Saesaie Tsaeda Emba", "Ahferom", "Tahtay Maichew", "Qolla Temben", "Endamehoni", "Ofla", "Alamata", "Chencha", "Arbaminch Zuria")
	kebeles <- c("Gase", "Debicha", "Shamena Sefer", "Kajima", "Hirede", "Wajakero", "Wara Zegerara", "Bugie", "Girara", "Gemora", "Hawara", "Minno", "Gemesha", "Morsito", "Hage",
		"Lalo Gerbe", "Woyira Lalo", "Mogo Terara", "Moche", "Aftir", "Mahibere Woini", "Aynalem", "Hangoda", "Mai Megelta", "Serro", "Mai Siye", "Akab Seat", "Adaha", "Simret",
		"Zata", "Falla", "Timuga", "Gerjelle", "Holo'o", "Gindo Gambella", "Kolla Shara", "Zegete Bakole", "Jarra Gelelcha", "Galo Argisa", "Jarra Hinessa", "Guna Bonuchara",
		"Kacha Chumeta", "Demala Debyebera", "Bu'ma")

	hh <- data.frame(
		hhid = as.character(ra$HHID),
		date = sprintf("20%02d-%02d-%02d", ra$A24C, ra$A24B, ra$A24A),
		adm1 = c("SNNPR", "Tigray")[ra$A01B],
		adm2 = zones[ra$A02B],
		adm3 = woredas[ra$A03B],
		adm4 = kebeles[ra$A04B],
		location = carobiner::fix_name(ra$A05B, "title"),
		treatment = c("participant", "control")[ra$FARMTYPE],
		## hours, minutes, seconds
		latitude = ra$BPLG + ra$BPLM / 60 + ra$BPLS / 3600,
		longitude = ra$BPLOG + ra$BPLOM / 60 + ra$BPLOS / 3600,
		elevation = ra$BPAL
	)
	hh$latitude[!(ra$BPLG %in% 5:15)] <- NA
	hh$longitude[!(ra$BPLOG %in% 34:40) | is.na(hh$latitude)] <- NA
	hh$latitude[is.na(hh$longitude)] <- NA
	hh$elevation[!(hh$elevation > 1000 & hh$elevation < 4000)] <- NA

	## the median of the woreda if there are no (good) coordinates
	woreda <- aggregate(cbind(wlat=latitude, wlon=longitude) ~ adm3, data=hh, FUN=median)
	woreda <- rbind(woreda, data.frame(adm3=c("Qolla Temben", "Endamehoni"), wlat=c(13.67, 12.78), wlon=c(39.00, 39.54)))
	hh <- merge(hh, woreda, by="adm3", all.x=TRUE)
	i <- is.na(hh$latitude) | abs(hh$latitude - hh$wlat) > 0.3 | abs(hh$longitude - hh$wlon) > 0.3
	hh$latitude[i] <- hh$wlat[i]
	hh$longitude[i] <- hh$wlon[i]
	hh$geo_from_source <- !(hh$adm3 %in% c("Qolla Temben", "Endamehoni"))
	hh$geo_source <- ifelse(hh$geo_from_source, NA, "LLM memory")
	hh$geo_uncertainty <- ifelse(i, 15000, 100)
	hh$wlat <- hh$wlon <- NULL

	size <- aggregate(cbind(hh_size = MID_CODE) ~ HHID, data=rb, FUN=length)
	size$HHID <- as.character(size$HHID)
	hh <- merge(hh, size, by.x="hhid", by.y="HHID", all.x=TRUE)
	head <- data.frame(
		hhid = as.character(rb$HHID),
		sex = c("male", "female")[rb$MSEX + 1],
		age = rb$AGE,
		education_years = rb$EDUCATION
	)[rb$RSHH %in% 0, ]
	head$age[head$age < 12] <- NA
	head$education_years[head$education_years > 20] <- NA
	hh <- merge(hh, head[!duplicated(head$hhid), ], by="hhid", all.x=TRUE)

	d1 <- data.frame(
		hhid = as.character(rbelg$HHID),
		season = "belg",
		plot_id = as.character(rbelg$BPLOT),
		code = rbelg$BC,
		field_size = rbelg$BAREA_ha,
		## quintals
		harvest = ifelse(rbelg$BUP == 1, rbelg$BTP * 100, NA),
		sold = rbelg$BSOLD * 100
	)
	d2 <- data.frame(
		hhid = as.character(rmeher$HHID),
		season = "meher",
		plot_id = as.character(rmeher$MPLOT),
		code = rmeher$MCD,
		field_size = rmeher$MAREA_ha,
		harvest = rmeher$MTP * 100,
		sold = rmeher$MSOLD * 100
	)
	## the codes are the same for the seasons, except for 15, 16, 19 and 23
	d2$code[d2$code %in% c(15, 16, 23)] <- NA
	d2$code[d2$code %in% 19] <- 15
	d1$code[d1$code %in% c(25, 31)] <- NA
	d2$code[d2$code %in% 25] <- NA
	d <- rbind(d1, d2)
	d <- d[!is.na(d$code) & !(d$field_size %in% c(0, 99.99)), ]

	crops <- data.frame(
		code = c(1:15, 16:24, 26:30, 32:36),
		crop = c("potato", "sweetpotato", "maize", "wheat", "barley", "teff", "sorghum", "common bean", "chickpea", "faba bean", "millet", "pea", "enset", "cabbage", "grass pea",
			"fenugreek", "wheat;barley", "chili pepper", "cassava", "taro", "onion", "yam", "taro", "sesame", "cotton", "tomato", "ginger", "carrot", "finger millet",
			"garlic", "oats", "sugarcane", "yam", "beetroot"),
		yield_part = c("tubers", "roots", "grain", "grain", "grain", "grain", "grain", "seed", "seed", "seed", "grain", "seed", "rhizome", "leaves", "seed",
			"seed", "grain", "fruit", "roots", "tubers", "bulbs", "tubers", "tubers", "seed", "bolls", "fruit", "rhizome", "roots", "grain",
			"bulbs", "grain", "stems", "tubers", "roots")
	)
	d <- merge(d, crops, by="code", all.x=TRUE)
	d$yield <- d$harvest / d$field_size
	d$yield[d$harvest == 0 | d$field_size < 0.01] <- NA
	grain <- d$yield_part %in% c("grain", "seed")
	d$yield[(grain & d$yield > 10000) | d$yield > 60000] <- NA
	d$percentage_sold <- 100 * d$sold / d$harvest
	d$percentage_sold[d$harvest %in% 0 | d$percentage_sold > 100] <- NA

	## management of the largest potato field
	p <- data.frame(
		hhid = as.character(rp$HH_ID),
		season = c("belg", "meher")[rp$F5],
		crop = "potato",
		timad = ifelse(rp$F5 == 1, rp$F4A, rp$F4B) * 0.25,
		planting_date = sprintf("20%02d-%02d-%02d", rp$F6C, rp$F6B, rp$F6A),
		variety = c("Bulle", "Jalene", "Gudene", "Wechecha", "Guassa", "Gera", "Menagesha", "Digemegn", "Tolcha", "local")[rp$VU_1],
		seed_source = c("own", "neighbours (free)", "outside village (free)", "neighbours (bought)", "cooperative", "NGO, extension or research")[rp$SS_1],
		seed_rate = rp$QS_1 * 100,
		OM_used = rp$F11 == 1,
		fertilizer_used = rp$F12 == 1,
		DAP = ifelse(rp$F12 == 0 | rp$F13AA %in% 0, 0, ifelse(rp$F13AB == 1, rp$F13AA, NA)),
		urea = ifelse(rp$F12 == 0 | rp$F13BA %in% 0, 0, ifelse(rp$F13BB == 1, rp$F13BA, NA))
	)
	p <- p[!is.na(p$season) & !is.na(p$timad) & p$timad > 0, ]
	p$seed_rate <- p$seed_rate / p$timad
	p$fertilizer_amount <- (p$DAP + p$urea) / p$timad
	p$N_fertilizer <- (0.18 * p$DAP + 0.46 * p$urea) / p$timad
	p$P_fertilizer <- 0.46 * p$DAP / 2.29 / p$timad
	p$K_fertilizer <- 0
	p$fertilizer_type <- ifelse(is.na(p$DAP) | is.na(p$urea), NA, c("none", "DAP", "urea", "DAP;urea")[1 + (p$DAP > 0) + 2 * (p$urea > 0)])
	## these amounts are not possible for a small field; probably another area unit
	p$seed_rate[p$seed_rate > 10000 | p$seed_rate == 0] <- NA
	i <- which(p$fertilizer_amount > 1500)
	p[i, c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA
	p$DAP <- p$urea <- NULL

	## sweetpotato field
	s <- data.frame(
		hhid = as.character(rs$HH_ID),
		season = c("belg", "meher")[rs$G9],
		crop = "sweetpotato",
		timad = NA,
		planting_date = sprintf("20%02d-%02d-%02d", rs$G10C, rs$G10B, rs$G10A),
		variety = ifelse(rs$G13A == 1, "Gadisa", ifelse(rs$G13B == 1, "Koka-6", ifelse(rs$G13G == 1, "Ogansagen", NA)))
	)
	s <- s[!is.na(s$season), ]
	m <- carobiner::bindr(p, s)
	## no planting date, or an impossible date
	m$planting_date[is.na(as.Date(m$planting_date, "%Y-%m-%d"))] <- NA

	## link to the largest field with the crop in the same season
	d <- d[order(d$hhid, d$season, d$crop, -d$field_size), ]
	first <- !duplicated(d[c("hhid", "season", "crop")])
	d <- merge(cbind(d, first), m, by=c("hhid", "season", "crop"), all.x=TRUE)
	bad <- !d$first | (d$crop == "potato" & (is.na(d$timad) | abs(d$timad - d$field_size) > 0.1 * d$field_size))
	d[bad, setdiff(names(m), c("hhid", "season", "crop"))] <- NA

	## only the year is known for the other fields
	d$planting_date[is.na(d$planting_date)] <- "2010"

	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d <- d[!(names(d) %in% c("code", "harvest", "sold", "timad", "first", "fertilizer_used"))]

	d$country <- "Ethiopia"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	## records that were entered twice
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
