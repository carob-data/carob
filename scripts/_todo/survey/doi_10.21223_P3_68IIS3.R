# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop (ha)
# crop_sold: did the household sell (some of) the crop?
# extension_access: did the household receive technical assistance?

carob_script <- function(path) {

"
Dataset for: Baseline Survey for the OFDA 2016 Mitigating Drought Impacts on Livelihoods in Mozambique through Resilient, Nutritious Sweetpotato Project in the South of Mozambique

This dataset was carried out as the baseline survey for the Mitigating Drought Impacts in Southern Mozambique Through Resilient, Nutritious Sweet potato Project that has been implemented in 13 districts in the southern of Mozambique, namely Matutuine, Boane, Moamba, and Magude in Maputo province, Guija, Mabalane, Massangena, Chigubo, Chiculalacuala, and Mapai in Gaza province, and Funhalouro, Mabote and Govuro in Inhambane province. Primary data of about 1,200 households were collected in all 13 project target districts. The sample size was estimated using the multistage sampling method.
"

issues <- "
	It is not clear if the amount of sweetpotato harvested is the total of the year or for one harvest; it is taken to be the total. Yields are very variable because plots are small (median 50 m2) and areas and amounts are rounded.
	The crop 'beans' (feijoes) is taken to be cowpea because the region is dry. This is an interpretation; the data do not say which bean it is.
"

notes <- "
	The files with _v4 and _v5 have the same households and answers; v5 has new household numbers (1 to 1200) that are hh_id_new in v4. Only v5 is used.
	Only sweetpotato has harvest amounts. The other crops have the area and if they were sold.
	Harvests in cans of 5 or 20 liter have no yield because the weight is not known. A bag is 50 kg. Yield is NA if the area is below 20 m2, and if it is below 100 kg/ha or above 60 t/ha.
	White-fleshed (BDPB) and orange-fleshed (BDPA) sweetpotato have separate records, from the files on planting and harvest. The sweetpotato rows of the general crop table are only used for sales.
	Coordinates are stored as degrees, minutes and seconds (250307.4 is 25 03 07.4). Coordinates far from the other households in the district were replaced with the median of the district.
	The altitude column is mostly 3 to 5, which is probably the accuracy of the GPS; not used.
	The season is 2015/16. Sweetpotato is planted and harvested in all months.
	NOT PROCESSED: months of planting, harvest and sale; prices of sweetpotato (48 records; price does not fit with the unit); gifts; vine quantities and dissemination; reasons for (not) growing OFSP.
	NOT PROCESSED: nutrition, food security, climate events, knowledge and attitudes, processing and storage, diseases, membership of household.
"

	uri <- "doi:10.21223/P3/68IIS3"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "HH_location_&_Quality_control_v5.dta"]
	f2 <- ff[basename(ff) == "HH_Characteristics_&_Composition_v5.dta"]
	f3 <- ff[basename(ff) == "Area_Total_&_Cultivated_Highland_v5.dta"]
	f4 <- ff[basename(ff) == "Area_Total_&_Cultivated_Lowland_v5.dta"]
	f5 <- ff[basename(ff) == "Crop_Production_&_Area_v5.dta"]
	f6 <- ff[basename(ff) == "SP_&_OFSP_Planting_v5.dta"]
	f7 <- ff[basename(ff) == "SP_&_OFSP_Harvest_v5.dta"]
	f8 <- ff[basename(ff) == "SP_&_OFSP_Sale_Gift_v5.dta"]
	f9 <- ff[basename(ff) == "OFSP_Production_Varieties_Name_v5.dta"]
	f10 <- ff[basename(ff) == "OFSP_Production_Source_of_Vines_v5.dta"]
	f11 <- ff[basename(ff) == "LIVESTOCK_Ownership_v5.dta"]
	f12 <- ff[basename(ff) == "LABOUR_hire_v5.dta"]
	f13 <- ff[basename(ff) == "Extension_Access_1_v5.dta"]
	f14 <- ff[basename(ff) == "Association_Membership_1_v5.dta"]

	# household
	r1 <- haven::as_factor(haven::read_dta(f1, encoding="latin1"))
	# household members
	r2 <- haven::zap_labels(haven::read_dta(f2, encoding="latin1"))
	# land
	r3 <- haven::zap_labels(haven::read_dta(f3, encoding="latin1"))
	r4 <- haven::zap_labels(haven::read_dta(f4, encoding="latin1"))
	# crops
	r5 <- haven::zap_labels(haven::read_dta(f5, encoding="latin1"))
	# sweetpotato
	r6 <- haven::zap_labels(haven::read_dta(f6, encoding="latin1"))
	r7 <- haven::zap_labels(haven::read_dta(f7, encoding="latin1"))
	r8 <- haven::zap_labels(haven::read_dta(f8, encoding="latin1"))
	r9 <- haven::as_factor(haven::read_dta(f9, encoding="latin1"))
	r10 <- haven::as_factor(haven::read_dta(f10, encoding="latin1"))
	# livestock, labour, extension, association
	r11 <- haven::zap_labels(haven::read_dta(f11, encoding="latin1"))
	r12 <- haven::zap_labels(haven::read_dta(f12, encoding="latin1"))
	r13 <- haven::zap_labels(haven::read_dta(f13, encoding="latin1"))
	r14 <- haven::zap_labels(haven::read_dta(f14, encoding="latin1"))

### households
	d1 <- data.frame(
		hhid = as.integer(r1$hh_id),
		country = "Mozambique",
		adm1 = trimws(as.character(r1$prov)),
		adm2 = trimws(as.character(r1$dist)),
		adm3 = trimws(gsub("[ -]+(sede|se)$", "", tolower(iconv(trimws(r1$pa), "UTF-8", "ASCII//TRANSLIT")))),
		location = carobiner::fix_name(trimws(r1$ald), "title"),
		sex = c("Masculino"="male", "Feminino"="female")[as.character(r1$gender_hh_head)],
		latitude = -(r1$lat %/% 10000 + (r1$lat %/% 100) %% 100 / 60 + r1$lat %% 100 / 3600),
		longitude = r1$logi %/% 10000 + (r1$logi %/% 100) %% 100 / 60 + r1$logi %% 100 / 3600
	)
	# spelling of the administrative posts
	d1$adm3 <- gsub("-", " ", d1$adm3)
	d1$adm3[grepl("^cani|^kani", d1$adm3)] <- "canicado"
	d1$adm3[grepl("^ch.*(guene|goene|geune|guoene)$|^chungoene$", d1$adm3)] <- "chivonguene"
	d1$adm3[grepl("^funhal", d1$adm3)] <- "funhalouro"
	d1$adm3[grepl("^(ghuija|guja)$", d1$adm3)] <- "guija"
	d1$adm3[grepl("^(magude|mgude)", d1$adm3)] <- "magude"
	d1$adm3[grepl("^mass[ei]ng|^massang", d1$adm3)] <- "massangena"
	d1$adm3[d1$adm3 == "maabote"] <- "mabote"
	d1$adm3[d1$adm3 == "moamaba"] <- "moamba"
	d1$adm3[d1$adm3 == "chicunlacula"] <- "chicualacuala"
	d1$adm3[d1$adm3 == "ndindiza"] <- "dindiza"
	d1$adm3[grepl("eduardo mond", d1$adm3)] <- "eduardo mondlane"
	d1$adm3[grepl("nova +mambone", d1$adm3)] <- "nova mambone"
	d1$adm3[d1$adm3 %in% c("panjane", "pajane")] <- "panjane"
	d1$adm3[grepl("^pess", d1$adm3)] <- "pessene"
	d1$adm3[grepl("^simi?ao", d1$adm3)] <- "simiao mabote"
	d1$adm3[d1$adm3 %in% c("tlavene", "tlhavene", "tihavene", "ihavene")] <- "tlhavene"
	d1$adm3[grepl("^mubang", d1$adm3)] <- "mubanguene"
	d1$adm3[d1$adm3 %in% c("zimane", "zimone")] <- "zimane"
	d1$adm3[d1$adm3 %in% c("zinave", "zinane", "zineve", "zivane")] <- "zinave"
	d1$adm3 <- carobiner::fix_name(d1$adm3, "title")
	d1$adm3[d1$adm3 == ""] <- NA

	# date as DMMYYYY. The survey was in November and December 2016; there are errors in the year
	x <- r1$date_interview
	day <- x %/% 1000000
	month <- (x %/% 10000) %% 100
	d1$interview_date <- ifelse(day %in% 1:31 & month %in% 11:12, sprintf("2016-%02d-%02d", month, day), "2016")

	# coordinates more than 0.7 degree from the median of the district
	i <- which(is.na(d1$latitude) | is.na(d1$longitude))
	d1$latitude[i] <- d1$longitude[i] <- NA
	lat <- ave(d1$latitude, d1$adm2, FUN=\(x) median(x, na.rm=TRUE))
	lon <- ave(d1$longitude, d1$adm2, FUN=\(x) median(x, na.rm=TRUE))
	d1$geo_from_source <- !is.na(d1$latitude)
	i <- which(abs(d1$latitude - lat) > 0.7 | abs(d1$longitude - lon) > 0.7)
	d1$latitude[i] <- round(lat[i], 4)
	d1$longitude[i] <- round(lon[i], 4)
	d1$geo_uncertainty <- ifelse(d1$geo_from_source, 100, 50000)
	d1$geo_uncertainty[i] <- 50000

	geo <- data.frame(
		adm2 = c("Boane", "Chicualacuala", "Chigubo", "Funhalouro", "Govuro", "Guija", "Mabalane", "Mabote", "Magude", "Mapai", "Massangena", "Matutuine", "Moamba"),
		latitude = c(-26.0439, -22.0833, -22.8333, -23.0833, -21.2167, -24.5167, -23.7500, -22.0500, -25.0250, -22.8500, -21.5500, -26.4333, -25.6000),
		longitude = c(32.3261, 31.6833, 33.5167, 34.3833, 34.9667, 33.0000, 32.6167, 34.1500, 32.6517, 31.9667, 32.9667, 32.6833, 32.2333)
	)
	i <- which(!d1$geo_from_source)
	m <- match(d1$adm2[i], geo$adm2)
	d1$latitude[i] <- geo$latitude[m]
	d1$longitude[i] <- geo$longitude[m]

	# head of household
	i <- which(r2$relationship == 1)
	d2 <- data.frame(
		hhid = r2$hh_id[i],
		age = floor(r2$age_months[i] / 12),
		education = c("none", paste("standard", 1:12), "higher", "literate")[r2$education[i] + 1],
		education_years = ifelse(r2$education[i] > 12, NA, r2$education[i])
	)
	d2$age[which(d2$age > 105)] <- NA
	i <- which(r2$age_months < 60)
	d3 <- data.frame(
		hhid = d2$hhid,
		hh_size = as.integer(table(r2$hh_id)[as.character(d2$hhid)]),
		hh_child_5 = as.integer(table(factor(r2$hh_id[i], levels=d2$hhid)))
	)

	# farm area in uplands and lowlands: total (1), cultivated (2) and number of fields (3 or 4), in m2 (1) or ha (2)
	land <- data.frame(
		hhid = c(r3$hh_id, r4$hh_id),
		item = c(r3$cont, ifelse(r4$cont_2 == 4, 3, r4$cont_2)),
		value = c(r3$area_1, r4$area_2),
		unit = c(r3$unity_1, r4$unity_2)
	)
	# without a unit, areas of 100 and more are m2
	i <- which(land$item < 3 & (land$unit == 1 | (is.na(land$unit) & land$value >= 100)))
	land$value[i] <- land$value[i] / 10000
	land <- aggregate(value ~ hhid + item, land, sum)
	land <- reshape(land, idvar="hhid", timevar="item", direction="wide")
	d4 <- data.frame(
		hhid = land$hhid,
		farmland = ifelse(land$value.1 == 0, NA, land$value.1),
		cropland_used = ifelse(land$value.2 == 0, NA, land$value.2),
		n_fields = as.integer(ifelse(land$value.3 == 0 | land$value.3 > 20, NA, land$value.3))
	)

	# 500 and 3000 ha
	d4$farmland[which(d4$farmland > 50)] <- NA
	d4$cropland_used[which(d4$cropland_used > 50)] <- NA

	# bull, cow, goat, sheep, chicken, duck, rabbit, turkey, pig, other
	tlu <- c(0.7, 0.7, 0.1, 0.1, 0.01, 0.01, 0.02, 0.01, 0.2, 0)
	i <- r11$number_livestock_owned * tlu[r11$animal_code]
	i[is.na(i)] <- 0
	d5 <- aggregate(list(TLU = i), list(hhid = r11$hh_id), sum)

	d6 <- data.frame(hhid = r12$hh_id, hired_labour = r12$hire_perm_seaso_labour == 1)
	d7 <- data.frame(hhid = r13$hh_id_new, extension_access = r13$hh_head_received_ta == 1)
	d8 <- data.frame(hhid = r14$hh_id, cooperative_member = r14$hh_head_associated == 1)

	d1 <- merge(d1, d2, by="hhid")
	d1 <- merge(d1, d3, by="hhid")
	d1 <- merge(d1, d4, by="hhid")
	d1 <- merge(d1, d5, by="hhid")
	d1 <- merge(d1, d6, by="hhid")
	d1 <- merge(d1, d7, by="hhid")
	d1 <- merge(d1, d8, by="hhid")

### other crops. 5 is "beans", see issues; 6 and 7 are sweetpotato
	crops <- c("maize", "rice", "sorghum", "pearl millet", "cowpea", NA, NA, "cassava", "groundnut", "pumpkin", "fruit", "pea", "potato", "vegetable", "sunflower", "sesame", "sugarcane", "cashew", "coconut", "tobacco", "cotton", "watermelon")
	d9 <- data.frame(
		hhid = r5$hh_id,
		crop = crops[r5$crop_code],
		crop_area = ifelse(r5$crop_area_15_16 == 0, NA, r5$crop_area_15_16 / 10000),
		crop_sold = r5$crop_sold_15_16 == 1
	)
	d9 <- d9[r5$crop_produced_15_16 == 1 & !is.na(d9$crop), ]

### sweetpotato, white (1) and orange (2) flesh
	d10 <- data.frame(
		hhid = r6$hh_id,
		type = r6$sp_planting_cod,
		crop_area = ifelse(r6$planted_area_m2 == 0, NA, r6$planted_area_m2 / 10000)
	)
	d11 <- data.frame(
		hhid = r7$hh_id,
		type = r7$sp_harvested_cod,
		harvested = r7$quanty_harvested,
		# bag of 50 kg, kg, cans
		production = r7$quanty_harvested * c(50, 1, NA, NA)[ifelse(r7$quanty_harvested_unity == 0, NA, r7$quanty_harvested_unity)]
	)
	d12 <- data.frame(
		hhid = r8$hh_id,
		type = r8$sp_sale_supply_cod,
		crop_sold = r8$quanty_sold_supplied_bag_kg > 0,
		crop_amount_sold = ifelse(r8$quanty_sold_supplied_bag_kg == 0, NA, r8$quanty_sold_supplied_bag_kg) * c(50, 1, NA, NA, NA)[ifelse(r8$quanty_sold_supplied_unity == 0, NA, r8$quanty_sold_supplied_unity)]
	)
	# sold in the crop table: orange (6) and other (7) sweetpotato
	i <- which(r5$crop_code %in% 6:7 & r5$crop_sold_15_16 == 1)
	sold <- paste(r5$hh_id[i], ifelse(r5$crop_code[i] == 6, 2, 1))

	d10 <- merge(d10, d11, by=c("hhid", "type"))
	# types 3 and 4 are gifts
	d10 <- merge(d10, d12, by=c("hhid", "type"))
	d10 <- d10[!is.na(d10$crop_area) | d10$harvested > 0, ]
	# 1000 bags
	d10$crop_amount_sold[which(d10$crop_amount_sold > 10000)] <- NA
	d10$crop_sold[paste(d10$hhid, d10$type) %in% sold] <- TRUE
	d10$crop <- "sweetpotato"
	d10$variety_type <- c("non-OFSP", "OFSP")[d10$type]
	d10$flesh_color <- c("white", "orange")[d10$type]
	d10$yield <- ifelse(d10$crop_area < 0.002, NA, d10$production / d10$crop_area)
	d10$yield[which(d10$yield < 100 | d10$yield > 60000)] <- NA
	d10$yield_part <- "roots"
	d10$yield_isfresh <- TRUE

	# varieties and vine source of OFSP
	v <- r9[!is.na(r9$ofsp_produced_importance_ranl) & r9$ofsp_produced_importance_ranl != "Nao sabe", ]
	d13 <- aggregate(list(variety = as.character(v$ofsp_produced_importance_ranl)), list(hhid = v$hh_id), \(x) paste(unique(x), collapse=";"))
	sources <- c("Compra"="purchase", "Governo"="government", "Vizinho"="neighbor", "Vizinha"="neighbor", "Familiares"="relatives", "Outro"="other", "ONG"="NGO", "Produtor de ramas"="vine multiplier")
	s <- as.character(r10$source_vines_if_crop_ofsp)
	i <- !is.na(s)
	s <- sources[s]
	# "Producao propria"
	s[is.na(s)] <- "own farm"
	d14 <- aggregate(list(seed_source = s[i]), list(hhid = r10$hh_id[i]), \(x) paste(unique(x), collapse=";"))
	d13$type <- d14$type <- 2
	d10 <- merge(d10, d13, by=c("hhid", "type"), all.x=TRUE)
	d10 <- merge(d10, d14, by=c("hhid", "type"), all.x=TRUE)
	d10$type <- d10$harvested <- d10$production <- NULL

	d <- carobiner::bindr(d9, d10)
	d <- merge(d1, d, by="hhid")
	d$hhid <- as.character(d$hhid)

	d$planting_date <- "2015"
	d$harvest_date <- "2016"
	d$survey_year <- 2016L
	# the households are the unit of the survey; there are no trials
	d$trial_id <- "OFDA_baseline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
