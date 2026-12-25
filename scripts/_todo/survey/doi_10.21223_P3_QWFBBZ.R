# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Replication Data for: Marando Bora Project Baseline Survey

The Marando Bora (MB) project was implemented by the International Potato Center (CIP) in collaboration with 12 other partners in the Lake Zone region, Tanzania from October 2009 to June 2012. The project's aim was to improve the quantity and quality of food for 150,000 Tanzanian households in the Lake Zone region by strengthening the availability and accessibility of quality planting material of improved and local sweetpotato varieties. The specific objectives of the MB project were to provide: i) high yielding and consumer preferred sweetpotato varieties; ii) orange-fleshed sweetpotato (OSFP) varieties with adequate supplies of beta-carotene to tackle Vitamin A deficiency (VAD) problem; iii) disease free planting materials for increased root and vine production; iv) timely access to vines for early planting; v) training for decentralized vines multipliers (DVMs) and farmers about vines conservation and maintenance of vine quality; vi) communication products to enhance awareness about benefits of using disease-free vines, benefits of OFSP varieties, and sources of quality sweetpotato vines. The MB project's theory of change (TOC) was to improve food and nutrition security and enhance farmers' incomes by implementing several activities including production and distribution of clean planting materials; training farmers' about vines conservation; training of farmer multipliers and provision of improved white and orange fleshed SP varieties among others.
The Marando Bora Baseline survey objective was to address the main problems associated with sweetpotato vine availability and distribution by developing a sustainable seed system for sweetpotato. It used voucher and mass distribution strategies to address these problems. Using decentralized vine multipliers in the communities and mass distribution, the project ensured timely access to planting vines at the beginning of the rainy season.
"

	issues <- "
	The survey has no yields that can be used. See notes.
"

	notes <- "
	Household survey in September 2010, about the crops of the 12 months before the interview.
	434 of the 621 households were also in the endline survey (doi:10.21223/P3/ZQJNRS), with the same hhid.
	One record for each household and crop: sweetpotato (all types), orange-fleshed sweetpotato, and cassava.
	The questions about the other sweetpotato may include the orange-fleshed sweetpotato.
	field_size is the total area of the crop.
	The harvest date is the first month with a major harvest, or a minor harvest if there was none.
	disease_severity is for cassava brown streak disease, as reported by the farmer.
	Sex, age and education are of the head of the household.
	The coordinates are for the district.
	MISSING: planting dates, varieties, fertilizer use.
	NOT PROCESSED: harvests of sweetpotato and cassava. They were asked as the frequency and amount in months with a minor or major harvest. In the endline survey, the yields that follow from this are not related to the reported harvests.
	NOT PROCESSED: harvest of the three most productive crops (without area).
	NOT PROCESSED: vine exchange, sales, knowledge, groups, credit, food security, diets, and assets other than livestock.
"

	uri <- "doi:10.21223/P3/QWFBBZ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIP; WUR",
		publication = NA,
		project = "Marando Bora",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		related_to = "doi:10.21223/P3/ZQJNRS",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	fhh <- ff[basename(ff) == "mbbase_pg1_cover_page.dta"]
	fmem <- ff[basename(ff) == "mbbase_pg2_adult_demog.dta"]
	fland <- ff[basename(ff) == "mbbase_pg4_agricultural land.dta"]
	fsp <- ff[basename(ff) == "mbbase_pg7_sweetpotato_production.dta"]
	flive <- ff[basename(ff) == "mbbase_pg20_livestock and fishery.dta"]

	rhh <- haven::read_dta(fhh, encoding="latin1")
	rmem <- haven::read_dta(fmem, encoding="latin1")
	rland <- haven::read_dta(fland, encoding="latin1")
	rsp <- haven::read_dta(fsp, encoding="latin1")
	rlive <- haven::read_dta(flive, encoding="latin1")

	hv <- as.matrix(sapply(rsp[paste0("SP11", LETTERS[1:12])], as.numeric))
	first <- apply(hv, 1, function(x) c(which(x == 2), which(x == 1))[1])
	d <- data.frame(
		hhid = as.character(rsp$hhid),
		crop = ifelse(rsp$SP09 == 4, "cassava", "sweetpotato"),
		flesh_color = ifelse(rsp$SP09 == 9, "orange", NA),
		field_size = as.numeric(rsp$SP16A),
		# October 2009 to September 2010
		harvest_date = c(sprintf("2009-%02d", 10:12), sprintf("2010-%02d", 1:9))[first],
		disease = ifelse(rsp$SP09 == 4 & rsp$SP06 == 1, "cassava brown streak", NA),
		disease_severity = c("low", "medium", "high")[match(rsp$SP07, 1:3)]
	)
	d$disease_severity[is.na(d$disease)] <- NA
	# there is a row for each of the three crops, also if it is not grown
	d <- d[rsp$SP16B == 3 & d$field_size > 0, ]

	i <- match(d$hhid, rland$hhid)
	d$farmland_owned <- as.numeric(rland$L01)[i]
	d$cropland_used <- as.numeric(rland$L02)[i]
	d$n_fields <- as.integer(rland$L03)[i]

	head <- rmem[rmem$D3 == 1, ]
	i <- match(d$hhid, head$hhid)
	d$sex <- c("female", "male")[match(head$D2[i], 0:1)]
	d$age <- 2010 - as.numeric(head$D4)[i]
	d$education <- as.character(cut(as.numeric(head$D7)[i], c(-1, 0, 6, 7, 10, 11, 13, 22), c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "advanced secondary", "tertiary")))

	i <- match(d$hhid, rhh$hhid)
	d$hh_size <- as.numeric(rhh$A08B1)[i]
	d$cooperative_member <- as.numeric(rhh$A08B3)[i] == 1
	d$country <- "Tanzania"
	d$adm1 <- as.character(haven::as_factor(rhh$A01))[i]
	d$adm2 <- as.character(haven::as_factor(rhh$A02))[i]
	d$adm3 <- carobiner::fix_name(gsub("\u0092", "'", as.character(haven::as_factor(rhh$A03))[i]), "title")
	d$location <- carobiner::fix_name(gsub("\u0092", "'", as.character(haven::as_factor(rhh$A04))[i]), "title")
	d$elevation <- as.numeric(rhh$A15G)[i]
	d$interview_date <- sprintf("2010-%02d-%02d", as.integer(rhh$A16B), as.integer(rhh$A16A))[i]

	geo <- data.frame(
		adm2 = c("Bunda", "Geita", "Ilemela", "Magu", "Misungwi", "Musoma", "Nyamagana", "Sengerema", "Ukerewe"),
		latitude = c(-2.0500, -2.8725, -2.4500, -2.5896, -2.8500, -1.5000, -2.5164, -2.6419, -2.0333),
		longitude = c(33.8667, 32.2295, 32.9167, 33.4381, 33.0833, 33.8000, 32.9175, 32.6225, 33.0167)
	)
	i <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[i]
	d$longitude <- geo$longitude[i]
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"

	d$trial_id <- "Marando Bora baseline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	animals <- c("cattle", "goat", "sheep", "pig", "chicken", "rabbit", "duck", "donkey")
	v <- paste0("LSF02", c("B", "C", "D", "E", "F", "G", "H", "J"))
	long <- data.frame(
		hhid = rep(as.character(rlive$hhid), length(v)),
		animal = rep(animals, each=nrow(rlive)),
		heads = as.numeric(unlist(rlive[v]))
	)
	long <- long[long$heads >= 0 & long$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
