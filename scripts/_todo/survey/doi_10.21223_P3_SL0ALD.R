# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop (ha)
# crop_sold: did the household sell (some of) the crop?

carob_script <- function(path) {

"
Dataset for: Nutritious Orange-Fleshed Sweetpotat (OFSP) For Niassa - Baseline Household Survey

Relevant information on the challenges and opportunities of the project were considered for the benefit of the project results. In fact, most of the findings from the study were used as the baseline reference for evaluating the impact of the project's intervention in the project target areas three years later, including activities on seed system, crop sales, marketing, nutrition and food security in general.  This baseline survey was conducted between from July 8 to August 23, 2013, and overall, 396 households were visited in 24 villages distributed across the 8 districts surveyed. Overall, about 90% of the farmers interviewed in the present study had agriculture as the most important activity. Among the farmers who mentioned sweetpotato, only about 12% of the households produced OFSP due to earlier dissemination efforts by IIAM and partners.  However, only 2.3% of households' total landholding was under sweetpotato, while 1.3% was plated with OFSP. Although the high number of farmers producing sweetpotatoes, the area under production is relatively small, with an average of 300 m2 per household. In general, sweetpotato was mostly (79%) produced for consumption, while 21% of the interviewees mentioned the sale.  Overall, farmer-to-farmer exchange of planting material was the most important source of sweetpotato planting material. Most farmers obtain sweetpotato planting material from their own plots (69%). However, some considerable farmers depend on vines from neighbors (23%), and about 7% from relatives. There was not any reference related to the selling of planting material. In seed system, vine conservation is one of the critical activities during the sweetpotato production cycle. Vines must be read for planting even after a long dry season. According to the results from this study, most (65%) of sweetpotato is planted 2-3 after the beginning of the raining season. At this moment, vines must be ready for planting. In general, the majority (94%) of sweetpotato farmers usually conserve their vines. The typical methods of conservation include leave some portions of the plot without harvesting (60%) for later sprouting, establish small fenced plots in lowlands (28%), and conservation in small plots near their houses (15%).   Important to note was the fact that most of the selling of the fresh roots was conducted in local marketplaces (64%) as opposed to the farm gate (6%).  This means that most of the farmers had to transport their products to local markets and other places in the urban (30%) areas to sell their produce.  Vitamin A knowledge, farmers' practices, attitude and perception on sweetpotato was further assessed.  One of the most important objectives of this project is to address vitamin A deficiency through the consumption of OFSP. Overall, both male (70%) and female (66%) have heard about vitamin A. Although not important, in general, the results indicate that there were slightly more men than women informed about vitamin A among the respondents of this study. The most important source vitamin A information for the women was the health unit (50%), while for the men was the radio (44%) program aired in local language. In general, the use of radio with programs in local languages is more effective for men than women, while, most of the women can be effectively reached by using the heath unit.
"

issues <- "
	The area with sweetpotato or cassava is below 100 m2 for more than half of the records (median 50 m2), but the report has a minimum of 100 m2 and a median of 300 to 400 m2; kept as in the data.
	Pages 2 to 72 have no usable household number and were joined by row order; is that acceptable? The names of the respondents on pages 1, 2, 9 and 10 agree for 98% of the rows.
	The value labels and the form refer to 2010 and 2008/2009, but the report says that the data are for the 2012/13 cropping season; 2012/13 is used.
"

notes <- "
	No yield. The harvest of sweetpotato and cassava (months x times x quantity) gives yields from 0 to more than 1000 t/ha (median about 40 t/ha), because of the unclear areas and harvest frequency.
	hhid is the household number on the form, with the row number if it is missing, and a suffix if it is used for more than one household.
	Four households were entered twice (nearly all answers are the same); one record of each was removed.
	The latitude and longitude labels are swapped in the raw data. Coordinates far from the other households in the district were replaced with the median of the district.
	Sweetpotato is split in OFSP and non-OFSP. Intercropping, vine source, manure and fertilizer were asked for sweetpotato only, not by variety type. Sales of sweetpotato are not split and are with the non-OFSP record.
	The 'beans' are taken to be common bean.
	Bags sold are given as 'kg bag, equivalent in maize'. That weight is used, but a bag with sweetpotato is taken to be 72.45% of that, as in doi:10.21223/P3/P9TJCO.
	NOT PROCESSED: harvest of the three most important crops (no area); harvest of sweetpotato and cassava (see above); page 72 (sales of sweetpotato and cassava, also in page 62).
	NOT PROCESSED: vine exchange, pests, vine conservation, root storage, variety traits, labour division, assets, income sources, groups, food security, nutrition, vitamin A knowledge.
"

	uri <- "doi:10.21223/P3/SL0ALD"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = "Nutritious OFSP for Niassa",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 65
	)

	f1 <- ff[basename(ff) == "Niassa baseline pag_1.sav"]
	f2 <- ff[basename(ff) == "Niassa baseline pag_2.sav"]
	f41 <- ff[basename(ff) == "Niassa baseline pag_41.sav"]
	f5 <- ff[basename(ff) == "Niassa baseline pag_5.sav"]
	f51 <- ff[basename(ff) == "Niassa baseline pag_51.sav"]
	f62 <- ff[basename(ff) == "Niassa baseline pag_62.sav"]
	f71 <- ff[basename(ff) == "Niassa baseline pag_71.sav"]
	f8 <- ff[basename(ff) == "Niassa baseline pag_8.sav"]
	f10 <- ff[basename(ff) == "Niassa baseline pag_10.sav"]
	f12 <- ff[basename(ff) == "Niassa baseline pag_12.sav"]
	f14 <- ff[basename(ff) == "Niassa baseline pag_14.sav"]
	f20 <- ff[basename(ff) == "Niassa baseline pag_20.sav"]

	# identification
	r1 <- haven::zap_labels(haven::read_sav(f1))
	# household members (the first is the head)
	r2 <- haven::zap_labels(haven::read_sav(f2))
	# land
	r41 <- haven::zap_labels(haven::read_sav(f41))
	# crops produced and sold
	r5 <- haven::zap_labels(haven::read_sav(f5))
	# other crops (all variables of r5, and more)
	r51 <- haven::zap_labels(haven::read_sav(f51))
	# crop sales
	r62 <- haven::zap_labels(haven::read_sav(f62))
	# area and harvest of sweetpotato and cassava
	r71 <- haven::zap_labels(haven::read_sav(f71))
	# labour and credit
	r8 <- haven::zap_labels(haven::read_sav(f8))
	# source of vines
	r10 <- haven::zap_labels(haven::read_sav(f10))
	# sweetpotato practices
	r12 <- haven::zap_labels(haven::read_sav(f12))
	# sweetpotato varieties
	r14 <- haven::zap_labels(haven::read_sav(f14))
	# livestock
	r20 <- haven::zap_labels(haven::read_sav(f20))

### households
	# All pages have the same 402 households in the same order. "row" is the key.
	# If there is a respondent name on page 9 or 10, it matches a name on page 1 of the same row in 98% of the cases (4% with one row of shift)
	stopifnot(all(sapply(list(r2, r41, r5, r51, r62, r71, r8, r10, r12, r14, r20), nrow) == nrow(r1)))

	d1 <- data.frame(
		row = 1:nrow(r1),
		hhid = make.unique(ifelse(is.na(r1$A05HHID), paste0("row", 1:nrow(r1)), r1$A05HHID)),
		country = "Mozambique",
		adm1 = "Niassa",
		# from the data dictionary
		adm2 = c("19"="Lago", "20"="Sanga", "21"="Muembe", "22"="Chimbunila", "23"="Lichinga", "27"="Mandimba", "28"="Cuamba", "29"="Mecanhelas")[as.character(r1$DISTRICT)],
		latitude = -(r1$DEGREES + (r1$MINUTES + r1$D_MINTS / 1000) / 60),
		longitude = r1$DEG_E + (r1$MIN_E + r1$D_M_E / 1000) / 60,
		# Niassa is between 400 (Lake Malawi: 474) and 1850 m
		elevation = ifelse(r1$ELEVATION < 400 | r1$ELEVATION > 1850, NA, r1$ELEVATION),
		interview_date = carobiner::parse_dates(r1$A16_DATE, order="dmy"),
		sex = c("male", "female", "female", "female")[ifelse(r1$A07SHH %in% 1:4, r1$A07SHH, NA)],
		hh_size = ifelse(r1$RPEAPLO == 0, NA, r1$RPEAPLO),
		cooperative_member = r1$MFARMER == 1,
		# year of birth
		age = ifelse(r2[["D4_BORN$01"]] > 1910 & r2[["D4_BORN$01"]] < 2000, 2013 - r2[["D4_BORN$01"]], NA),
		education = c("none or pre-school", paste("standard", 1:12))[r2[["D7_EDU$01"]] + 1],
		education_years = ifelse(r2[["D7_EDU$01"]] > 12, NA, r2[["D7_EDU$01"]]),
		farmland_owned = as.numeric(sub(",", ".", ifelse(trimws(r41$L01HA) == "", NA, r41$L01HA))),
		cropland_used = as.numeric(sub(",", ".", ifelse(trimws(r41$L02HA) == "", NA, r41$L02HA))),
		hired_labour = ifelse(r8$L01 %in% 0:3, r8$L01 > 0, NA),
		credit_access = ifelse(r8$C02RC %in% 0:1, r8$C02RC == 1, NA),
		TLU = rowSums(cbind(0.7 * r20$LS01CT, 0.1 * r20$LS01GO, 0.1 * r20$LS01C, 0.2 * r20$LS01P, 0.01 * r20$LS01CK, 0.02 * r20$LS01R, 0.01 * r20$LS01DK, 0.01 * r20$LS01GT), na.rm=TRUE)
	)
	d1$TLU[is.na(r20$LS01CT) & is.na(r20$LS01GO) & is.na(r20$LS01CK)] <- NA
	# the survey was between 8 July and 23 August 2013
	d1$interview_date[which(d1$interview_date < "2013-07-01" | d1$interview_date > "2013-08-31")] <- NA
	# has never applied for credit
	d1$credit_access[r8$C01AC %in% 0] <- FALSE

	# Median of the GPS coordinates by district, to replace outliers. geo_uncertainty is about the radius of the district
	geo <- aggregate(cbind(lat=latitude, lon=longitude) ~ adm2, d1, median)
	i <- match(d1$adm2, geo$adm2)
	bad <- is.na(i) | abs(d1$latitude - geo$lat[i]) > 0.8 | abs(d1$longitude - geo$lon[i]) > 0.5
	d1$geo_from_source <- !bad
	d1$latitude <- ifelse(bad, geo$lat[i], d1$latitude)
	d1$longitude <- ifelse(bad, geo$lon[i], d1$longitude)
	d1$geo_uncertainty <- ifelse(bad, 50000, 1000)
	d1$geo_source <- ifelse(bad, "median of the GPS coordinates in the district", "GPS")

	# These households are entered twice: rows 40, 41 and 42 are also in rows 179, 178 and 177, with another number; row 402 is a copy of 141
	d1 <- d1[-c(177:179, 402), ]

### crops produced and sold
	grown <- c(maize="MAZE01", rice="RICE02", sorghum="SORGHUM03", cassava="CASSAVA04", sweetpotato="SWP05", OFSP="OFSP10", "common bean"="BEANS06", groundnut="GROUN07", banana="BANANA08", vegetable="VEGT09",
		tobacco="P24TB", "bell pepper"="P24PA", "chili pepper"="P24CL", pineapple="P24PP", sunflower="P24SF", sesame="P24SS", sugarcane="P24SC", cashew="P24CN", coconut="P24CCN")
	sold <- c("MAZ01", "RI02", "SOR03", "CASS04", "SW05", "OF10", "BE06", "GR07", "BA08", "VEG09", "P25TO", "P25PK", "P24CHL", "P25PIN", "P25SNF", "P25SES", "P25SCN", "P25CAN", "P25COC")
	d2 <- data.frame(
		row = rep(1:nrow(r51), length(grown)),
		crop = rep(names(grown), each=nrow(r51)),
		grown = unlist(r51[grown]) == 1,
		crop_sold = unlist(r51[sold]) == 1
	)

### area of OFSP, other sweetpotato and cassava. The three rows of the form were not always used in that order
	name <- tolower(c(r71[["SP08$1"]], r71[["SP08$2"]], r71[["SP08$3"]]))
	unit <- c(r71[["SP16U$1"]], r71[["SP16U$2"]], r71[["SP16U$3"]])
	d3 <- data.frame(
		row = rep(1:nrow(r71), 3),
		crop = rep(c("OFSP", "sweetpotato", "cassava"), each=nrow(r71)),
		crop_area = as.numeric(sub(",", ".", trimws(c(r71[["SP16Q$1"]], r71[["SP16Q$2"]], r71[["SP16Q$3"]])))) * c(0.0001, 0.4046863, 1)[ifelse(unit %in% 1:3, unit, NA)]
	)
	d3$crop[grepl("^m.*[dn]io?ca", name)] <- "cassava"
	d3$crop[name == "batata"] <- "sweetpotato"
	# 100 and 500 ha were probably square meters
	d3$crop_area[which(d3$crop_area == 0 | d3$crop_area > 10)] <- NA
	d3 <- aggregate(crop_area ~ row + crop, d3, sum)

### sales
	code <- c("algodao"="cotton", "amendoim"="groundnut", "amendoin"="groundnut", "amenduim"="groundnut", "ananas"="pineapple", "arroz"="rice", "b.doce"="sweetpotato", "b.reno"="potato",
		"banana"="banana", "bananas"="banana", "banas"="banana", "batadoce"="sweetpotato", "batata"="sweetpotato", "batata doce"="sweetpotato", "batata rena"="potato", "batata reno"="potato",
		"batatadoce"="sweetpotato", "cana"="sugarcane", "cana de acucar"="sugarcane", "feijao"="common bean", "feijoes"="common bean", "gergelim"="sesame", "girassol"="sunflower",
		"mandioca"="cassava", "mapira"="sorghum", "milho"="maize", "milmo"="maize", "nilho"="maize", "morango"="strawberry", "paprica"="bell pepper", "reno"="potato", "tabaco"="tobacco", "tomate"="tomato",
		"vagetais"="vegetable", "vegetais"="vegetable", "vegetal"="vegetable", "vejeta"="vegetable", "vejetais"="vegetable")
	# kg by unit: kg, unit, bags (equivalent in maize) of 100, 90, 70, 60, 50, 25 and 10 kg, cans, tons, ox-cart
	kg <- c(1, NA, 100, 90, 70, 60, 50, 25, 10, NA, NA, NA, NA, NA, 1000, NA)
	unit <- unlist(r62[grep("^S07U", names(r62))])
	d4 <- data.frame(
		row = rep(1:nrow(r62), 10),
		crop = unname(code[tolower(trimws(unlist(r62[grep("^S03CRS", names(r62))])))]),
		crop_amount_sold = unlist(r62[grep("^S07Q", names(r62))]) * kg[ifelse(unit %in% 1:16, unit, NA)],
		unit = unit,
		revenue = as.numeric(gsub(",", ".", gsub("[^0-9.,]", "", unlist(r62[grep("^S09S", names(r62))]))))
	)
	d4 <- d4[!is.na(d4$crop), ]
	# maize bags with sweetpotato (units 3 to 9)
	i <- d4$crop %in% c("sweetpotato", "OFSP") & d4$unit %in% 3:9
	d4$crop_amount_sold[i] <- 0.7245 * d4$crop_amount_sold[i]
	d4$crop_amount_sold[which(d4$crop_amount_sold == 0)] <- NA
	d4$revenue[which(d4$revenue == 0)] <- NA
	d4 <- aggregate(cbind(crop_amount_sold, revenue) ~ row + crop, d4, sum, na.action=na.pass)
	d4$crop_price <- d4$revenue / d4$crop_amount_sold
	# 0.1 or 1000 MZN/kg are errors in the unit or the amount
	d4$crop_price[which(d4$crop_price < 0.5 | d4$crop_price > 200)] <- NA
	d4$currency <- ifelse(is.na(d4$crop_price), NA, "MZN")
	d4$revenue <- NULL
	d4$insales <- TRUE

	d <- merge(d2, d3, by=c("row", "crop"), all=TRUE)
	d <- merge(d, d4, by=c("row", "crop"), all=TRUE)
	d$crop_sold[!is.na(d$insales)] <- TRUE
	d <- d[d$grown %in% TRUE | !is.na(d$crop_area) | !is.na(d$insales), ]
	# most households with OFSP only also ticked sweetpotato
	ofsp <- d$row[d$crop == "OFSP"]
	d <- d[!(d$crop == "sweetpotato" & d$row %in% ofsp & is.na(d$crop_area) & is.na(d$insales)), ]
	d$grown <- d$insales <- NULL
	d$variety_type <- c(OFSP="OFSP", sweetpotato="non-OFSP")[d$crop]
	d$crop[d$crop == "OFSP"] <- "sweetpotato"

### sweetpotato practices and varieties
	incrop <- c("1"="maize", "3"="sorghum", "4"="cassava", "6"="common bean", "7"="groundnut")
	mixed <- cbind(incrop[as.character(r12$K18C1)], incrop[as.character(r12$K18C2)], incrop[as.character(r12$K18C3)], incrop[as.character(r12$K18C4)])
	# varieties. Descriptions by color (white, yellow, orange flesh) are kept as such
	v <- tolower(trimws(c(r14$K40VR1, r14$K40VR2, r14$K46, r14$K46A)))
	v[v %in% c("", "0", "mandioca", "nao sabe")] <- NA
	v[grepl("^[ck]am?[mp]?[pa]?[a-z]*le[mn][a-z]*d[oa]$|^campal|^campele|^campan", v)] <- "campalendo"
	v[grepl("^ca[cgq]u?[ue]", v)] <- "caguela"
	v[grepl("^n?[ck]alo|^kolote", v)] <- "calote"
	v[grepl("hi[cs]s?i[rv]o|^shussiro", v)] <- "chissiro"
	v[grepl("^n?[ck]a[wu]a?", v) & !grepl("ncawarala|cawanala", v)] <- "ncawambudje"
	v[grepl("^jh?o", v)] <- "john"
	v[grepl("^tanzan", v)] <- "tanzania"
	v[grepl("[uo]lenga", v)] <- "bulenga"
	v[grepl("b[ri]+an[ck]", v)] <- "white flesh"
	v[grepl("amar|p.amer", v)] <- "yellow flesh"
	v[grepl("a?l?aranj|b.d.p.a$", v)] <- "orange flesh"
	v[v %in% "vermelha"] <- "red"
	v <- matrix(carobiner::fix_name(v, "title"), ncol=4)
	paste2 <- function(m) apply(m, 1, \(x) if (all(is.na(x))) NA else paste(unique(x[!is.na(x)]), collapse=";"))

	d5 <- data.frame(
		row = 1:nrow(r12),
		crop = "sweetpotato",
		seed_source = c("own farm", "neighbor", "neighbor", "relatives", "farmer group", "research institution", "vine multiplier", "NGO", "other")[ifelse(r10$SD02 == 0, NA, r10$SD02)],
		intercropped = ifelse(r12$K17 %in% 1:3, r12$K17 > 1, NA),
		intercrops = paste2(mixed),
		OM_used = ifelse(r12$K21 %in% 0:3, r12$K21 %in% c(1, 3), NA),
		fertilizer_used = ifelse(r12$K21 %in% 0:3, r12$K21 %in% c(2, 3), NA)
	)
	d5$intercrops[!(d5$intercropped %in% TRUE)] <- NA
	d5$OM_type <- c("none", "unknown")[d5$OM_used + 1]
	d5$fertilizer_type <- c("none", "unknown")[d5$fertilizer_used + 1]
	d5$N_fertilizer <- d5$P_fertilizer <- d5$K_fertilizer <- ifelse(d5$fertilizer_used, NA, 0)
	d <- merge(d, d5, by=c("row", "crop"), all.x=TRUE)

	d6 <- data.frame(
		row = rep(1:nrow(r14), 2),
		variety_type = rep(c("non-OFSP", "OFSP"), each=nrow(r14)),
		variety = c(paste2(v[, 1:2]), paste2(v[, 3:4]))
	)
	d6 <- d6[!is.na(d6$variety), ]
	d <- merge(d, d6, by=c("row", "variety_type"), all.x=TRUE)

	d <- merge(d1, d, by="row")
	d$row <- NULL

	# main season; harvest in 2013
	d$planting_date <- "2012"
	d$survey_year <- 2013L
	# the households are the unit of the survey; there are no trials
	d$trial_id <- "Niassa_baseline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
