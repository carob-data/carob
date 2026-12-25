# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# irrigation_method: bottle (a plastic bottle with small holes next to the plant)

## NEW VARIABLES
# mulched (logical): was mulch applied?
# trenches (logical): are there trenches to conserve water in the field?
# grass_bunds (logical): are there grass bunds in the field?
# pruned (logical): were the trees or shrubs pruned or desuckered?
# pest_traps (logical): were pest traps used?

carob_script <- function(path) {

"
Enhancing Resilient and Adaptive Agricultural Livelihoods In Uganda—Scaling of Successful Technologies - 2024 Annual Outcome Survey Dataset.

The Activity aims to improve smallholder farmers’ livelihoods through increased incomes resulting from increased yields, better organization, and coordination of farmers, improved post-harvest handling, and improved business models. The scaling will encompass the targeting of a broader geographical coverage, a more significant number of beneficiaries adopting and utilizing the successful technologies, tools, approaches, and lessons, and in engaging with more private and public stakeholders, thereby enhancing the resilience of agricultural livelihoods. The activity covers 18 districts in six regions of Uganda, which were selected based on the USAID GFSS ZOI. These include districts in Central Uganda (Luweero and Nakaseke); Northern Uganda (Gulu, Oyam, Lira, and Apac); Eastern Uganda (Mbale, Manafwa, Sironko, and Iganga); Karamoja (Abim); Southwestern Uganda (Rakai, Isingiro, Ntungamo, and Bushenyi); and Western Uganda (Kabarole, Kamwenge, and Bundibugyo).
"

	issues <- "
	Beneficiary age is empty in the raw data.
	About 115 of the 756 GPS points are not in the reported district.
	The questionnaire does not say if coffee is cherries, parchment or clean beans; it is taken to be clean beans.
	Beans are assumed to be common bean; the species is not stated.
	Variety and pesticide names are as given by the farmers; some can not be identified.
"

	notes <- "
	One record for each household, crop (coffee, bean, maize) and season with a crop area or harvest.
	The coffee area was asked once and is used for both seasons. For coffee, harvest_date is the year of the season.
	Areas are in acres (1 acre is 0.4046863 ha) and harvests in kg. field_size is the total area of the crop.
	Zero harvests are NA. Yields below 10 or above 10,000 kg/ha are NA, also if the area is below 0.005 ha.
	Two longitudes with a missing or wrong digit were corrected. Three missing GPS points use the median of the parish or district.
	cooperative_member is TRUE if the name of a farmer group or cooperative was given.
	Shocks were asked for the household for the past 12 months, not by crop.
	hh_income is the farm and off-farm income of two seasons; amounts between 0 and 1,000 UGX are NA.
	Shade trees per ha of coffee are in tree_density.
	'Mechanical' weeding includes hoes and slashers in the questionnaire.
	NOT PROCESSED: area by practice, who takes decisions, gap filling, stumping, water harvesting, shade tree species.
	NOT PROCESSED: other soil and cultural practices (text), post-harvest handling, food security.
	NOT PROCESSED: names and phone numbers of respondents.
"

	uri <- "doi:10.25502/1bst-0536/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; NARO",
		publication = NA,
		related_to = "survey:doi_10.25502_jwb9-3t24_d",
		project = "ERAAL",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "usaid_eraal_activity_iita-naro_annual_outcome_survey.csv"]
	r <- read.csv(f, na.strings = c("", "NA", "N/A"), fileEncoding = "CP1252")

	yesno <- c(Yes=TRUE, No=FALSE)

	## income (UGX) from two seasons. Amounts below 1000 UGX are not possible
	income <- data.frame(r$ERAAL36, r$ERAAL37, r$ERAAL38, r$ERAAL39)
	income[income > 0 & income < 1000] <- NA

	group_name <- tolower(trimws(r$ERAAL26))

	hh <- data.frame(
		hhid = as.character(r$ID),
		interview_date = substr(r$ERAAL11, 1, 10),
		survey_year = 2024L,
		country = "Uganda",
		adm1 = carobiner::fix_name(trimws(r$ERAAL22), "title"),
		adm3 = carobiner::fix_name(trimws(r$ERAAL23), "title"),
		adm4 = carobiner::fix_name(trimws(r$ERAAL24), "title"),
		location = carobiner::fix_name(trimws(r$ERAAL25), "title"),
		latitude = as.numeric(r$latitude),
		longitude = as.numeric(r$longitude),
		elevation = as.numeric(r$altitude),
		geo_uncertainty = as.numeric(r$precision),
		geo_from_source = TRUE,
		geo_source = "GPS",
		sex = tolower(trimws(r$ERAAL28)),
		civil_status = tolower(trimws(r$ERAAL210)),
		education_years = as.numeric(r$ERAAL211),
		is_head = unname(yesno[r$ERAAL212]),
		cooperative_member = !(group_name %in% c("none", "non", "no", "nil", "na", "no cooperative")),
		farmland_owned = as.numeric(r$ERAAL31) * 0.4046863,
		farmland_rentedin = as.numeric(r$ERAAL32) * 0.4046863,
		farmland_rentedout = as.numeric(r$ERAAL33) * 0.4046863,
		cropland_used = as.numeric(r$ERAAL34) * 0.4046863,
		hh_income = rowSums(income),
		currency = "UGX",
		stress = paste0(
			ifelse(r$ERAAL51k %in% 1, "excess water;", ""),
			ifelse(r$ERAAL51l %in% 1, "drought;", ""),
			ifelse(r$ERAAL51o %in% 1, "disease;", ""),
			ifelse(r$ERAAL51p %in% 1, "pests;", ""),
			ifelse(r$ERAAL51d %in% 1, "theft;", ""))
	)
	hh$cooperative_member[is.na(group_name)] <- NA
	hh$stress <- gsub(";$", "", hh$stress)
	hh$stress[hh$stress == ""] <- ifelse(r$ERAAL51j[hh$stress == ""] %in% 1, "none", NA)
	hh$adm1[hh$adm1 == "Luweero"] <- "Luwero"
	hh$adm3[hh$adm3 == "Lwamaggwa"] <- "Lwamagwa"
	hh$adm3[hh$adm3 == "Kyeizoba"] <- "Kyeizooba"
	hh$adm4[hh$adm4 == "Nasuuti"] <- "Nasuti"
	hh$adm4[hh$adm4 == "Kindunduma"] <- "Kidunduma"
	hh$education_years[hh$education_years > 25] <- NA
	## altitude of 0 m is missing
	hh$elevation[hh$elevation == 0] <- NA

	## a digit is missing (3.027549) or wrong (20.28831) in two longitudes; the other households in the parish are at 30.28
	hh$longitude[hh$hhid == "407"] <- 30.27549
	hh$longitude[hh$hhid == "471"] <- 30.28831

	## three households without GPS: median of the other households in the parish or district
	i <- match(c("78", "378", "677"), hh$hhid)
	hh$latitude[i] <- c(0.6537, 1.1913, 1.1945)
	hh$longitude[i] <- c(32.7062, 34.3405, 34.3163)
	hh$geo_uncertainty[i] <- c(5000, 15000, 5000)
	hh$geo_source[i] <- "median of other households"
	hh$geo_from_source[i] <- FALSE

	d1 <- data.frame(
		hhid=as.character(r$ID), crop="coffee", season="second",
		planting_date=NA, harvest_date="2023",
		field_size=as.numeric(r$ERAAL411),
		harvest=as.numeric(r$ERAAL412),
		variety_type=r$ERAAL414,
		variety=r$ERAAL4141,
		biocide_used=unname(yesno[r$ERAAL417]),
		biocide_product=r$ERAAL4171,
		weeded=unname(yesno[r$ERAAL419]),
		herbicide_used=unname(yesno[r$ERAAL4110]),
		OM_used=unname(yesno[r$ERAAL4111]),
		fertilizer_used=unname(yesno[r$ERAAL4112]),
		line_sowing=NA,
		cover_crop_used=unname(yesno[r$ERAAL4115]),
		intercropped=unname(yesno[r$ERAAL4117]),
		bottle=unname(yesno[r$ERAAL4120]),
		drip=unname(yesno[r$ERAAL4121]),
		sprinkler=unname(yesno[r$ERAAL4122]),
		mulched=unname(yesno[r$ERAAL4123]),
		trenches=unname(yesno[r$ERAAL4124]),
		grass_bunds=unname(yesno[r$ERAAL4125]),
		pruned=unname(yesno[r$ERAAL4114]),
		pest_traps=unname(yesno[r$ERAAL415]),
		shade_trees=as.numeric(r$ERAAL41283)
	)
	d2 <- data.frame(
		hhid=as.character(r$ID), crop="coffee", season="first",
		planting_date=NA, harvest_date="2024",
		field_size=as.numeric(r$ERAAL411),
		harvest=as.numeric(r$ERAAL413),
		variety_type=r$ERAAL414,
		variety=r$ERAAL4141,
		biocide_used=unname(yesno[r$ERAAL417]),
		biocide_product=r$ERAAL4171,
		weeded=unname(yesno[r$ERAAL419]),
		herbicide_used=unname(yesno[r$ERAAL4110]),
		OM_used=unname(yesno[r$ERAAL4111]),
		fertilizer_used=unname(yesno[r$ERAAL4112]),
		line_sowing=NA,
		cover_crop_used=unname(yesno[r$ERAAL4115]),
		intercropped=unname(yesno[r$ERAAL4117]),
		bottle=unname(yesno[r$ERAAL4120]),
		drip=unname(yesno[r$ERAAL4121]),
		sprinkler=unname(yesno[r$ERAAL4122]),
		mulched=unname(yesno[r$ERAAL4123]),
		trenches=unname(yesno[r$ERAAL4124]),
		grass_bunds=unname(yesno[r$ERAAL4125]),
		pruned=unname(yesno[r$ERAAL4114]),
		pest_traps=unname(yesno[r$ERAAL415]),
		shade_trees=as.numeric(r$ERAAL41283)
	)
	d3 <- data.frame(
		hhid=as.character(r$ID), crop="common bean", season="second",
		planting_date="2023", harvest_date=NA,
		field_size=as.numeric(r$ERAAL421),
		harvest=as.numeric(r$ERAAL423),
		variety_type=r$ERAAL425,
		variety=r$ERAAL4251,
		biocide_used=unname(yesno[r$ERAAL427]),
		biocide_product=r$ERAAL4271,
		weeded=unname(yesno[r$ERAAL429]),
		herbicide_used=unname(yesno[r$ERAAL4211]),
		OM_used=unname(yesno[r$ERAAL4213]),
		fertilizer_used=unname(yesno[r$ERAAL4215]),
		line_sowing=unname(yesno[r$ERAAL4219]),
		cover_crop_used=NA,
		intercropped=NA,
		bottle=NA,
		drip=NA,
		sprinkler=NA,
		mulched=NA,
		trenches=unname(yesno[r$ERAAL4223]),
		grass_bunds=NA,
		pruned=NA,
		pest_traps=NA,
		shade_trees=NA
	)
	d4 <- data.frame(
		hhid=as.character(r$ID), crop="common bean", season="first",
		planting_date="2024", harvest_date=NA,
		field_size=as.numeric(r$ERAAL422),
		harvest=as.numeric(r$ERAAL424),
		variety_type=r$ERAAL426,
		variety=r$ERAAL4261,
		biocide_used=unname(yesno[r$ERAAL428]),
		biocide_product=r$ERAAL4281,
		weeded=unname(yesno[r$ERAAL4210]),
		herbicide_used=unname(yesno[r$ERAAL4212]),
		OM_used=unname(yesno[r$ERAAL4214]),
		fertilizer_used=unname(yesno[r$ERAAL4216]),
		line_sowing=unname(yesno[r$ERAAL4220]),
		cover_crop_used=NA,
		intercropped=NA,
		bottle=NA,
		drip=NA,
		sprinkler=NA,
		mulched=NA,
		trenches=unname(yesno[r$ERAAL4224]),
		grass_bunds=NA,
		pruned=NA,
		pest_traps=NA,
		shade_trees=NA
	)
	d5 <- data.frame(
		hhid=as.character(r$ID), crop="maize", season="second",
		planting_date="2023", harvest_date=NA,
		field_size=as.numeric(r$ERAAL431),
		harvest=as.numeric(r$ERAAL433),
		variety_type=r$ERAAL435,
		variety=r$ERAAL4351,
		biocide_used=unname(yesno[r$ERAAL437]),
		biocide_product=r$ERAAL4371,
		weeded=unname(yesno[r$ERAAL439]),
		herbicide_used=unname(yesno[r$ERAAL4311]),
		OM_used=unname(yesno[r$ERAAL4313]),
		fertilizer_used=unname(yesno[r$ERAAL4315]),
		line_sowing=unname(yesno[r$ERAAL4321]),
		cover_crop_used=unname(yesno[r$ERAAL4319]),
		intercropped=NA,
		bottle=NA,
		drip=unname(yesno[r$ERAAL4323]),
		sprinkler=unname(yesno[r$ERAAL4325]),
		mulched=NA,
		trenches=unname(yesno[r$ERAAL4329]),
		grass_bunds=NA,
		pruned=NA,
		pest_traps=NA,
		shade_trees=NA
	)
	d6 <- data.frame(
		hhid=as.character(r$ID), crop="maize", season="first",
		planting_date="2024", harvest_date=NA,
		field_size=as.numeric(r$ERAAL432),
		harvest=as.numeric(r$ERAAL434),
		variety_type=r$ERAAL436,
		variety=r$ERAAL4361,
		biocide_used=unname(yesno[r$ERAAL438]),
		biocide_product=r$ERAAL4381,
		weeded=unname(yesno[r$ERAAL4310]),
		herbicide_used=unname(yesno[r$ERAAL4312]),
		OM_used=unname(yesno[r$ERAAL4314]),
		fertilizer_used=unname(yesno[r$ERAAL4317]),
		line_sowing=unname(yesno[r$ERAAL4322]),
		cover_crop_used=unname(yesno[r$ERAAL4320]),
		intercropped=NA,
		bottle=NA,
		drip=unname(yesno[r$ERAAL4324]),
		sprinkler=unname(yesno[r$ERAAL4327]),
		mulched=NA,
		trenches=unname(yesno[r$ERAAL4330]),
		grass_bunds=NA,
		pruned=NA,
		pest_traps=NA,
		shade_trees=NA
	)

	d <- rbind(d1, d2, d3, d4, d5, d6)

	## standard names for the varieties
	d$variety <- gsub("[\\[\\]()]", " ", tolower(d$variety), perl=TRUE)
	d$variety <- gsub("([0-9]) +long", "\\1;long", d$variety)
	d$variety <- paste0(";", gsub(" *([,;/&]| and ) *", ";", trimws(d$variety)), ";")
	variety_names <- c(
		"[^;]*(clonal|colonal|colono)[^;]*"="clonal", "([^;]*coron[^;]*|coral cut)"="Corona",
		"[^;]*(elite|alite|e-light)[^;]*"="elite", "[^;]*(robusta|robasta|robester|rubaster)[^;]*"="Robusta",
		"[^;]*arabica[^;]*"="Arabica", "(nyasaland|nasaland|nasland)"="Nyasaland", "sl ?([0-9]+)[.]?"="SL\\1",
		"kr *1 to 7"="KR1-KR7", "kr *([0-9])"="KR\\1", "(kr?|rk)( lines?| variety| distributed| doesn)?[^;0-9]*"="KR",
		"naro ?b?(eans?)? ?([0-9]+)"="NAROBEAN \\2", "naro ?b(ean)?"="NAROBEAN",
		"(nabe|nab|babe|nabin|naby|navin|n) ?([0-9]+)"="NABE \\2",
		"(and )?(nambaa?[lr]e|mbale) (omumpi|short|small)"="Nambale short", "(nambaa?[lr]e|mbale) (omuwanvu|long)"="Nambale long",
		"(naro bean |and )?nambaa?le( kanyebwa| [0-9])?"="Nambale", "kan[a-z]*wa"="Kanyebwa", "(black|green|yellow|white|red|big)( small)?( spotted)?( beans?| variety)"="\\1", "k ?(20|132)"="K\\1",
		"(naro- )?long(e|er)? *(five|5) *-? *d"="Longe 5D", "long(e|er)? *(five|5) *h?"="Longe 5", "((long(e|er)? *)?(ten|10) *-? *h[a-z]*)"="Longe 10H",
		"long(e|er)? *(ten|10)"="Longe 10", "long(e|er)? *([0-9]+) *h?"="Longe \\2", "long(e|er)? *6 *d"="Longe 6D",
		"m?ba[zsj][aou]+ka"="Bazooka", "n?dk *777"="DK777", "(dk *)?80?31"="DK8031", "dk *([0-9]+)"="DK\\1", "dk"="DK",
		"champion[^;]*"="Champion", "ki[po]e*ke"="Kipeke", "kawanda[^;]*"="Kawanda", "dt ?mark"="DT Mark", "tembo"="Tembo",
		## not a variety name
		"([0-9.]+|d|0|npk|big size|short|long|doesn[^;]*|not sure|[^;]*(cutting|seedling|cutti|cutim|farmers)[^;]*)"="")
	for (i in seq_along(variety_names)) {
		d$variety <- gsub(paste0("(?<=;)", names(variety_names)[i], "(?=;)"), variety_names[i], d$variety, perl=TRUE)
	}
	d$variety <- gsub("^;+|;+$", "", gsub(";+", ";", d$variety))
	d$variety[d$variety %in% c("", "NA")] <- NA

	## standard names for the pesticides
	d$biocide_product <- paste0(";", gsub(" *([,;/&]| and |[a-z]\\K *[.](?=[a-z])) *", ";", tolower(trimws(d$biocide_product)), perl=TRUE), ";")
	product_names <- c(
		"cyper[. ]rocket"="Cyper;Rocket", "rocket[ .]+tafuga"="Rocket;Tafgor", "rocket cyper"="Rocket;Cyper", "roc?ket[^;]*"="Rocket", "stri(ck|k)er[^;]*"="Striker",
		"(du+d+[uey]?|doodo|did|dude) ?(c|s|sc)yp?[^;]*"="Dudu Cyper", "cyper dudu"="Dudu Cyper",
		"(du+d+[uey]?|doodo) (a|e)[^;]*"="Dudu Acelamectin", "(dudu|dude) ?f[ea]n[^;]*"="Dudu Fenos",
		"(du+d+u|doodo) (match|march|much)"="Dudu Match", "(du+d+u)"="Dudu", "(s|c)yph?er"="Cyper",
		"(taf|tof|tuff|turf|tarf)[^;]*"="Tafgor", "nor?dox[^;]*"="Nordox", "copper oxychloride"="copper oxychloride",
		"(copper|cooper)[^;]*"="copper", "mancozebe?"="mancozeb", "victor[^;]*"="Victory", "karet[ae]"="Karate", "lala ?force"="Lala Force",
		"[^;]*(doesn|don't|does not|not sure|cotton pesticide|government|spectr?um)[^;]*"="unknown",
		## not a pesticide
		"([0-9.]+|[an]|na|can|none|urea|npk[^;]*|super *grow|n?omo|boa?o?ster|weed master)"="",
		"[^;]*( ash|ashes|herbs|organic|maize plus)[^;]*"="",
		"[^;]*(prun|pluck|sucker|stuckering|burning|planting|cutting|digging|trench|slashing|uproot|shade|bees|hand pick)[^;]*"="")
	for (i in seq_along(product_names)) {
		d$biocide_product <- gsub(paste0("(?<=;)", names(product_names)[i], "(?=;)"), product_names[i], d$biocide_product, perl=TRUE)
	}
	d$biocide_product <- gsub("^;+|;+$", "", gsub(";+", ";", d$biocide_product))
	d$biocide_product[d$biocide_product %in% c("", "NA")] <- NA
	d$biocide_used[!is.na(d$biocide_product)] <- TRUE

	## areas are in acres and harvests in kg
	d$field_size <- d$field_size * 0.4046863
	d$field_size[d$field_size == 0] <- NA
	d$harvest[d$harvest == 0] <- NA
	d <- d[!(is.na(d$field_size) & is.na(d$harvest)), ]
	d$yield <- d$harvest / d$field_size
	d$yield[d$yield < 10 | d$yield > 10000 | d$field_size < 0.005] <- NA
	d$harvest <- NULL
	d$tree_density <- d$shade_trees / d$field_size
	d$tree_density[d$field_size < 0.005 | d$tree_density > 2000] <- NA
	d$shade_trees <- NULL

	d$variety_type <- c("improved", "local")[match(d$variety_type, c("Yes", "No"))]
	d$OM_type <- c("farmyard manure", "none")[match(d$OM_used, c(TRUE, FALSE))]
	d$planting_method <- ifelse(d$line_sowing %in% TRUE, "line sowing", NA)
	d$line_sowing <- NULL

	## weeding with a hoe, slasher or machine is called "mechanical" in the questionnaire
	d$weeding_done <- d$weeded | d$herbicide_used
	d$weeding_method <- ifelse(d$weeded %in% TRUE, "manual or mechanical", NA)
	d$weeding_method[d$herbicide_used %in% TRUE] <- "chemical"
	d$weeding_method[(d$weeded %in% TRUE) & (d$herbicide_used %in% TRUE)] <- "manual or mechanical;chemical"
	d$weeding_method[d$weeding_done %in% FALSE] <- "none"
	d$weeded <- NULL

	d$irrigated <- d$bottle | d$drip | d$sprinkler
	d$irrigated[d$crop == "maize"] <- (d$drip | d$sprinkler)[d$crop == "maize"]
	d$irrigation_method <- paste0(ifelse(d$bottle %in% TRUE, "bottle;", ""), ifelse(d$drip %in% TRUE, "drip;", ""), ifelse(d$sprinkler %in% TRUE, "sprinkler;", ""))
	d$irrigation_method <- gsub(";$", "", d$irrigation_method)
	d$irrigation_method[d$irrigation_method == ""] <- NA
	d$irrigation_method[d$irrigated %in% FALSE] <- "none"
	d$bottle <- d$drip <- d$sprinkler <- NULL

	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$crop_cut <- FALSE

	d <- merge(hh, d, by="hhid")
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
