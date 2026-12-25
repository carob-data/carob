# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# planting_method: flat, mounds, ridges

carob_script <- function(path) {

"
Replication Data for: MAMA SASHA Baseline Survey

The Mama SASHA baseline survey is a key part of a project evaluation strategy aimed at assessing the impact of orange-fleshed sweetpotato (OFSP) on the health and nutritional status of women and children aged between 6 and 23 months and pregnant women. Sub-Saharan Africa is one of the regions with the highest estimated prevalence rates of sub-clinical vitamin A deficiency (VAD) and the risk is greatest among children less than five years of age and pregnant  & lactating women. Introducing OFSP as an agriculture and local community action linked to ante-natal health services (ANC) for pregnant women aims at improving and sustaining health and productivity.  Past studies have shown potential of the OFSP to improve the vitamin A status of children less than 5 years of age. The baseline survey was conducted from March to May 2011 in Bungoma and Busia counties of Western Province of Kenya.  This was a proof-of-concept study in which there were 4 intervention health facility catchment areas and 4 control areas.  A list of qualifying facilities for consideration was constructed and facilities randomly selected and assigned to either the control or intervetnion category.  This baseline survey presents data on; household demographic and socio economic characteristics, women knowledge and attitudes on vitamin A, nutrition, health care and sweetpotatoes, household farming & crop production, vitamin A rich-food consumption among the women and children aged 6-23 months, ANC and maternity utilization, nutritional status of the women and the children aged 6-23 months.
"

	issues <- "
	The survey has no yields that can be used. See notes.
	The area of the plot is an estimate by the farmer.
"

	notes <- "
	Household survey from March to May 2011, before the project started. One record for each sweetpotato plot.
	Households without a sweetpotato plot are not included.
	The endline survey (doi:10.21223/P3/M3ZMKR) had a new sample. The same hhid is not the same household.
	treatment is the type of village: with the Mama SASHA project (intervention) or without (control).
	The harvest date is the first month with a major harvest, or a minor harvest if there was none, in the 12 months before the interview. April to December is 2010.
	percentage_sold is the middle of a class (e.g. 17 for 10-24%), for all sweetpotato of the household in 2010.
	planting_method is what the household uses for sweetpotato.
	Sex, age and education are of the head of the household.
	The coordinates are for the district. The coordinates in the data were removed by the authors.
	MISSING: planting dates, varieties, fertilizer use.
	NOT PROCESSED: harvests. They were asked as the frequency and amount in months with a minor or major harvest, mostly in local units. This does not give reliable yields (median 24 t/ha).
	NOT PROCESSED: harvest of the three most productive crops (without area), knowledge, health, diets, and assets other than livestock.
"

	uri <- "doi:10.21223/P3/VSEUG6"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; KALRO; KEMRI; UTORONTO; PATH",
		publication = NA,
		project = "Mama SASHA",
		design = "quasi-experimental",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		related_to = "doi:10.21223/P3/M3ZMKR",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	fhh <- ff[basename(ff) == "Module A - Household Identification.dta"]
	fmem <- ff[basename(ff) == "Module B - Household Members 5 Years and Above.dta"]
	fkid <- ff[basename(ff) == "Module C - Household Members Less Than 5 Years.dta"]
	fland <- ff[basename(ff) == "Module I - Crop Production.dta"]
	fprac <- ff[basename(ff) == "Module J - SP Production -Part1.dta"]
	fplot <- ff[basename(ff) == "Module J - SP Production -Part2.dta"]
	fass <- ff[basename(ff) == "Module M1 - Household Assets.dta"]

	rhh <- haven::read_dta(fhh)
	rmem <- haven::read_dta(fmem)
	rkid <- haven::read_dta(fkid)
	rland <- haven::read_dta(fland)
	rprac <- haven::read_dta(fprac)
	rplot <- haven::read_dta(fplot)
	rass <- haven::read_dta(fass)

	crops <- data.frame(
		code = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 15, 16, 17, 20, 22, 28, 44, 50, 62, 71, 77, 85, 92, 93),
		crop = c("maize", "rice", "sorghum", "cassava", "sweetpotato", "common bean", "groundnut", "banana", "sweetpotato", "potato", "tobacco", "chili pepper", "chili pepper", "sunflower", "sesame", "sugarcane", "cowpea", "vegetable", "tomato", "cowpea", "pea", "soybean", "millet", "kale", "taro", "yam", "vegetable")
	)

	rplot <- rplot[!is.na(rplot$j06), ]
	hv <- as.matrix(sapply(rplot[paste0("j17_", 1:12)], as.numeric))
	first <- apply(hv, 1, function(x) c(which(x == 2), which(x == 1))[1])
	color <- cbind(ifelse(rplot$j12 == 1, "orange", NA), ifelse(rplot$j10 == 1, "white", NA), ifelse(rplot$j11 == 1, "yellow", NA))
	d <- data.frame(
		hhid = as.character(rplot$hhid),
		plot_id = as.character(rplot$j06),
		crop = "sweetpotato",
		# m2, acre, ha
		field_size = as.numeric(rplot$j08) * c(0.0001, 0.4046863, 1)[rplot$j09],
		flesh_color = apply(color, 1, function(x) paste(x[!is.na(x)], collapse=";")),
		landscape_position = c("homestead", "upland", "lowland")[rplot$j07],
		intercrops = ifelse(rplot$j14 == 0, "none", crops$crop[match(rplot$j15, crops$code)]),
		seed_source = c("own farm", "male neighbor or relative", "female neighbor or relative", "male neighbor or relative", "female neighbor or relative", "government or NGO", "government or NGO", "vine multiplier", "vine multiplier", NA)[rplot$j16],
		harvest_date = c(sprintf("2011-%02d", 1:3), sprintf("2010-%02d", 4:12))[first]
	)
	d$field_size[which(d$field_size <= 0)] <- NA
	d$intercrops[which(d$intercrops == "sweetpotato")] <- NA
	d$flesh_color[d$flesh_color == ""] <- NA

	i <- match(d$hhid, rprac$hhid)
	pm <- cbind(ifelse(rprac$j05c == 1, "flat", NA), ifelse(rprac$j05b == 1, "mounds", NA), ifelse(rprac$j05a == 1, "ridges", NA))
	pm <- apply(pm, 1, function(x) paste(x[!is.na(x)], collapse=";"))
	pm[pm == ""] <- NA
	d$planting_method <- pm[i]
	d$percentage_sold <- c(0, 5, 17, 37, 50, 62, 87, 100)[match(rprac$j23, 1:8)][i]

	# area of upland and lowland fields. Areas above 20 ha have the wrong unit
	i <- match(d$hhid, rland$hhid)
	ha <- c(0.0001, 0.4046863, 1)
	up <- ifelse(rland$i01a == 0, 0, as.numeric(rland$i02a) * ha[match(rland$i02a1, 1:3)])
	low <- ifelse(rland$i01b == 0, 0, as.numeric(rland$i02b) * ha[match(rland$i02b1, 1:3)])
	d$cropland_used <- (up + low)[i]
	d$cropland_used[which(d$cropland_used < 0.01 | d$cropland_used > 20)] <- NA
	d$n_fields <- as.integer(rland$i01a + rland$i01b)[i]

	head <- rmem[rmem$rshead == 1, ]
	i <- match(d$hhid, head$hhid)
	d$sex <- c("female", "male")[match(head$sex, 0:1)][i]
	d$age <- as.numeric(head$age)[i]
	d$age[which(d$age < 12 | d$age == 99)] <- NA
	d$education <- as.character(cut(as.numeric(head$educ), c(-1, 0, 7, 8, 11, 13, 19), c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "tertiary")))[i]
	n <- table(c(as.character(rmem$hhid), as.character(rkid$hhid)))
	d$hh_size <- as.numeric(n[d$hhid])

	i <- match(d$hhid, rhh$hhid)
	d$treatment <- ifelse(rhh$interv == 1, "intervention", "control")[i]
	d$country <- "Kenya"
	d$adm2 <- as.character(haven::as_factor(rhh$dist))[i]
	d$adm1 <- ifelse(d$adm2 == "Bunyala", "Busia", "Bungoma")
	d$adm3 <- carobiner::fix_name(as.character(haven::as_factor(rhh$loc)), "title")[i]
	d$location <- carobiner::fix_name(as.character(haven::as_factor(rhh$vil)), "title")[i]
	date <- sprintf("%04d-%02d-%02d", as.integer(rhh$a19c), as.integer(rhh$a19b), as.integer(rhh$a19a))
	# the survey was from March to May
	date[!(rhh$a19b %in% 3:5)] <- NA
	d$interview_date <- date[i]

	geo <- data.frame(
		adm2 = c("Bungoma East", "Bungoma North", "Bunyala", "Kimilili"),
		latitude = c(0.6000, 0.7833, 0.1000, 0.7833),
		longitude = c(34.7333, 34.8833, 34.0333, 34.7167)
	)
	i <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[i]
	d$longitude <- geo$longitude[i]
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"

	d$trial_id <- "Mama SASHA baseline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	long <- data.frame(
		hhid = as.character(rass$hhid),
		animal = c("cattle", "sheep", "goat")[match(rass$m01, 34:36)],
		heads = as.numeric(rass$m02)
	)
	long <- long[!is.na(long$animal) & long$heads >= 0 & long$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
