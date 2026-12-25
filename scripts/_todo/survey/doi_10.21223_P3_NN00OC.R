# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop (ha)
# crop_sold: did the household sell (some of) the crop?

carob_script <- function(path) {

"
Dataset for: The Viable Sweetpotato Technologies in Africa (VISTA)-Mozambique: The Baseline Survey  for Nampula and Zambezia Provinces

The baseline survey for Viable Sweetpotato Technologies in Africa (VISTA) project in Mozambique was conducted in May-June 2015 in four districts of Nampula province (Monapo, Meconta, Nampula-Rapale and Murrupula) and two of Zambezia province (Alto Molocue and Gurue) in Mozambique.  About 640 households were interviewed. Most of the visited households had at least one child less than 5 years old, and 54% of them were female. The average age of the household heads was 39 years, and most of them with fourth grade education level. Overall, about 10% of the household heads were women. Other relevant items included were related to farmer organizations, crop production, Seed system and related activities, farmers' practices, attitude and perception on sweetpotato, Vitamin A and other nutrition knowledge and household and individually dietary diversity.
"

issues <- "
	The 'beans' (feijao) are recorded as common bean, but could be cowpea in Nampula.
	Cassava yields are very low (median 0.5 t/ha); it is not known if the harvest is fresh or dried and if it is complete.
	The administrative post or locality does not belong to the district in a few records; kept as reported.
	Codes for the units of harvest overlap in the dictionary (e.g. 1 is 'KG' and '20 liters can'); 0 is taken to be a 25 liter can, 1 as kg, 10 to 14 as cans, and 15 as tons.
"

notes <- "
	One record for each of the two most important crops of the household in 2013/14, and one for sweetpotato if it was planted but is not one of these.
	Areas in m2 are mostly 20 to 100, with a harvest of several bags. These are probably side lengths, not areas; yields are median 20 to 100 t/ha. There is no yield if the crop area is below 0.02 ha.
	Bags of 10 to 100 kg (maize weight) were converted to kg; a bag with sweetpotato is taken to be 72.45% of that, as in doi:10.21223/P3/P9TJCO. Harvests in cans of 1 to 25 liter have no yield because the weight is not known.
	Yields above 10 t/ha for cereals, 5 t/ha for legumes and sesame, and 60 t/ha for roots, and below 20 kg/ha were set to NA.
	Planting method, vine source, varieties and sales were asked for sweetpotato as a whole, and are only in the sweetpotato records. variety has the improved orange-fleshed varieties that were planted.
	Coordinates are for the districts.
	NOT PROCESSED: intervention or control (only recorded for 139 households); amounts and prices of fertilizer (very few records); importance of markets; vine exchange; land rent.
	NOT PROCESSED: group activities, attitudes, vitamin A knowledge, dietary diversity.
"

	uri <- "doi:10.21223/P3/NN00OC"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=7,
		data_organization = "CIP",
		publication = NA,
		project = "VISTA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[grep("^PAGE 1_", basename(ff))]
	f2 <- ff[grep("^PAG2B_", basename(ff))]
	f4 <- ff[grep("^PAGE 4_", basename(ff))]
	f5 <- ff[grep("^PAGE 5_", basename(ff))]
	f6 <- ff[grep("^PAGE 6_", basename(ff))]
	f9 <- ff[grep("^PAGE 9_", basename(ff))]
	f11 <- ff[grep("Vine Dissemination", basename(ff))]
	f16 <- ff[grep("^PAG16_", basename(ff))]

	# household identification
	r1 <- haven::as_factor(haven::read_sav(f1))
	# household members
	r2 <- haven::zap_labels(haven::read_sav(f2))
	# land
	r4 <- haven::zap_labels(haven::read_sav(f4))
	# area and harvest of two crops
	r5 <- haven::zap_labels(haven::read_sav(f5))
	# sweetpotato fields
	r6 <- haven::zap_labels(haven::read_sav(f6))
	# sweetpotato sales
	r9 <- haven::zap_labels(haven::read_sav(f9))
	# source of vines
	r11 <- haven::zap_labels(haven::read_sav(f11))
	# sweetpotato varieties
	r16 <- haven::zap_labels(haven::read_sav(f16))

### households
	d1 <- data.frame(
		hhid = as.character(r1$T_RG),
		country = "Mozambique",
		adm1 = as.character(r1$A01),
		adm2 = as.character(r1$A02),
		adm3 = sub(" Sede$", "", as.character(r1$A03)),
		location = sub(" Sede$", "", as.character(r1$A04)),
		sex = c("Man"="male", "Woman"="female")[as.character(r1$A07_sex)],
		hh_size = as.integer(as.character(r1$A09)),
		hh_child_5 = as.integer(as.character(r1$A10A)),
		cooperative_member = c("No"=FALSE, "Yes"=TRUE)[as.character(r1$A08)],
		# the survey was in June 2015; there are a few errors in the year
		interview_date = ifelse(is.na(r1$A15A), "2015-06", sprintf("2015-06-%02d", as.integer(as.character(r1$A15A))))
	)
	# numeric codes without a label
	d1$adm3[grepl("^[0-9]+$", d1$adm3)] <- NA
	d1$location[grepl("^[0-9]+$", d1$location)] <- NA
	d1$hh_child_5[which(d1$hh_child_5 >= d1$hh_size)] <- NA

	geo <- data.frame(
		adm2 = c("Alto Molocue", "Gurue", "Meconta", "Monapo", "Murrupula", "Rapale"),
		latitude = c(-15.6458, -15.4636, -14.9833, -14.9167, -15.4500, -15.0500),
		longitude = c(37.6639, 36.9817, 39.8500, 40.3000, 38.6667, 39.2000),
		geo_uncertainty = 30000,
		geo_from_source = FALSE
	)
	d1 <- merge(d1, geo, by="adm2")

	i <- which(r2$B3_RL == 1)
	d2 <- data.frame(
		hhid = as.character(r2$T_RG[i]),
		age = r2$IDADE_HEAD[i],
		education = c("none or pre-school", paste("standard", 1:12))[ifelse(r2$B7_EDU[i] > 12, NA, r2$B7_EDU[i]) + 1],
		education_years = ifelse(r2$B7_EDU[i] > 12, NA, r2$B7_EDU[i])
	)
	d2 <- d2[!duplicated(d2$hhid), ]

	# land is in m2 (1) or in ha (3). Farms below 0.02 ha are errors in the unit or the area
	d4 <- data.frame(
		hhid = as.character(r4$T_RG),
		farmland_owned = r4$E07A * c("1"=0.0001, "3"=1)[as.character(r4$E07B)]
	)
	d4$farmland_owned[which(d4$farmland_owned < 0.02 | d4$farmland_owned > 50)] <- NA
	d1 <- merge(d1, d2, by="hhid", all.x=TRUE)
	d1 <- merge(d1, d4, by="hhid", all.x=TRUE)

### two most important crops
	crops <- c("1"="maize", "2"="rice", "3"="sorghum", "4"="cassava", "5"="sweetpotato", "6"="common bean", "7"="groundnut", "8"="banana", "10"="potato", "14"="pineapple", "16"="sesame", "17"="sugarcane", "50"="pea", "62"="soybean")
	# kg by unit. For the codes see "issues"
	kg <- c("1"=1, "3"=100, "4"=90, "5"=70, "6"=60, "7"=50, "8"=25, "9"=10, "15"=1000)
	tenure <- c("1"="owned", "2"="rented in", "3"="borrowed")
	fert <- c("1"="none", "2"="NPK", "3"="urea", "4"="unknown")

	# stack the columns for crop 1 and 2
	d5 <- lapply(1:2, function(i) {
		x <- r5[grep(paste0("[$]", i, "$"), names(r5))]
		names(x) <- sub("[$].$", "", names(x))
		data.frame(
			hhid = as.character(r5$T_RG),
			crop = unname(crops[as.character(x$E15A)]),
			crop_area = x$E16A * c("1"=0.0001, "3"=1)[as.character(x$E17A)],
			production = x$E34A * kg[as.character(x$E35A)],
			unit = x$E35A,
			seed = x$E23A * kg[as.character(x$E24A)],
			intercropped = ifelse(x$E18A %in% 0:1, x$E18A == 1, NA),
			land_tenure = tenure[as.character(x$E20A)],
			variety_type = c("0"="local", "1"="improved")[as.character(x$E22A)],
			fertilizer_used = ifelse(x$E26A %in% 0:1, x$E26A == 1, NA),
			fertilizer_type = fert[as.character(x$E27A)],
			OM_used = ifelse(x$E31A > 9000, NA, x$E31A > 0),
			# the 2013/14 season
			harvest_date = ifelse(x$E36A %in% 1:12, sprintf("2014-%02d", x$E36A), "2014")
		)
	})
	d5 <- do.call(rbind, d5)
	d5 <- d5[!is.na(d5$crop), ]
	# a crop listed twice
	d5 <- d5[!duplicated(d5[c("hhid", "crop")]), ]
	# organic fertilizer was also reported as fertilizer
	i <- which(d5$fertilizer_type == "none")
	d5$OM_used[i] <- TRUE
	d5$fertilizer_used[i] <- FALSE
	d5$fertilizer_type[!d5$fertilizer_used] <- "none"
	d5$fertilizer_type[d5$fertilizer_used & is.na(d5$fertilizer_type)] <- "unknown"
	d5$N_fertilizer <- d5$P_fertilizer <- d5$K_fertilizer <- ifelse(d5$fertilizer_used, NA, 0)
	d5$OM_type <- c("none", "unknown")[d5$OM_used + 1]

	# maize bags (units 3 to 9) with sweetpotato
	i <- which(d5$crop == "sweetpotato" & d5$unit %in% 3:9)
	d5$production[i] <- 0.7245 * d5$production[i]

	# areas of 100 and 500 ha
	d5$crop_area[which(d5$crop_area == 0 | d5$crop_area > 50)] <- NA
	# yields and seed rates are not credible for the small areas (see notes)
	large <- which(d5$crop_area >= 0.02)
	d5$yield <- d5$seed_rate <- NA_real_
	d5$yield[large] <- (d5$production / d5$crop_area)[large]
	d5$seed_rate[large] <- (d5$seed / d5$crop_area)[large]
	# these are planted with cuttings
	d5$seed_rate[d5$crop %in% c("cassava", "sweetpotato", "banana", "pineapple", "sugarcane", "potato") | d5$seed_rate == 0 | d5$seed_rate > 500] <- NA
	maxy <- ifelse(d5$crop %in% c("maize", "rice", "sorghum"), 10000, ifelse(d5$crop %in% c("common bean", "groundnut", "pea", "soybean", "sesame"), 5000, 60000))
	d5$yield[which(d5$yield < 20 | d5$yield > maxy)] <- NA
	d5$yield_part <- c("maize"="grain", "rice"="grain", "sorghum"="grain", "cassava"="roots", "sweetpotato"="roots", "common bean"="seed", "groundnut"="pod", "pea"="seed", "soybean"="seed",
		"sesame"="seed", "potato"="tubers", "banana"="fruit", "pineapple"="fruit", "sugarcane"="stems")[d5$crop]
	# unknown for cassava
	d5$yield_isfresh <- ifelse(d5$crop == "cassava", NA, TRUE)
	d5$production <- d5$seed <- d5$unit <- NULL

### sweetpotato
	# the pages have the same households in the same order, but are merged by household number
	names16 <- c(P13A="Jane", P13B="Namanga", P13C="Irene", P13D="Delvia", P13E="Erica", P13F="Melinda", P13G="Sumaia", P13H="Bela", P13I="Tio Joe", P13J="Gloria", P13K="Amelia", P13L="Ininda", P13M="Esther", P13N="Lourdes", P13O="Cecilia")
	d6 <- data.frame(
		hhid = as.character(r6$T_RG),
		n_fields = as.integer(rowSums(cbind(r6$G02A, r6$G03A), na.rm=TRUE)),
		land_prep_method = ifelse(r6$G06A %in% 1, ifelse(r6$G06B %in% 1, "open furrows;hilling", "open furrows"), ifelse(r6$G06B %in% 1, "hilling", NA))
	)
	d7 <- data.frame(
		hhid = as.character(r9$T_RG),
		crop_sold = r9$K01 == 1
	)
	d8 <- data.frame(
		hhid = as.character(r11$T_RG),
		seed_source = c("own farm", "neighbor", "neighbor", "relatives", "farmer group", "research institution", "vine multiplier", "vine multiplier", "NGO", NA, "other", "purchase", "friend", "farmer", "government", "local leader")[ifelse(r11$M02 == 0, NA, r11$M02)]
	)
	d9 <- data.frame(
		hhid = as.character(r16$T_RG),
		variety = apply(r16[names(names16)] == 1, 1, \(x) paste(names16[which(x)], collapse=";")),
		# out of 10 roots of the 2014 harvest
		flesh_color = apply(r16[c("P14A", "P14B", "P14C")] > 0, 1, \(x) paste(c("white", "yellow", "orange")[which(x)], collapse=";"))
	)
	d9 <- d9[!is.na(d9$hhid), ]
	d9$variety[d9$variety == ""] <- NA
	d9$flesh_color[d9$flesh_color == ""] <- NA

	d6 <- merge(d6, d7, by="hhid")
	d6 <- merge(d6, d8, by="hhid")
	d6 <- merge(d6, d9, by="hhid")
	d6$crop <- "sweetpotato"
	# households that did not plant sweetpotato in the last season
	d6 <- d6[d6$n_fields > 0 | d6$hhid %in% d5$hhid[d5$crop == "sweetpotato"], ]
	d6$n_fields[d6$n_fields == 0] <- NA

	d <- merge(d5, d6, by=c("hhid", "crop"), all=TRUE)
	d$harvest_date[is.na(d$harvest_date)] <- "2014"
	d <- merge(d1, d, by="hhid")

	d$planting_date <- "2013"
	d$survey_year <- 2015L
	# the households are the unit of the survey; there are no trials
	d$trial_id <- "VISTA_baseline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
