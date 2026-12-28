# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# residue_use: what the residue of the crop is used for
# food_shortage_months: months in which the household struggles to get sufficient food

## DUPLICATE
# 661 of the 1071 records are also in doi_10.25502_7e5e-c521 (scripts/agronomy).
# That dataset has all the variables of this one, and also plot sizes; its script uses the trial, but not the data on the fields.

carob_script <- function(path) {

"
N2Africa focal adapt trial, 2015, II

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	661 of the 1071 farms are also in 7e5e-c521.
	The plot sizes of the trial are not in this dataset, so its yields cannot be computed.
	The fields are for the 'last season'. It is not clear if that is the season of the trial (2015) or the one before.
	Farms in the west of Nigeria, and some in Ethiopia and Uganda, have no name of the district.
"

notes <- "
	This has the data on the farmers' own fields (up to four per farm), and not the trial. A record is a field with its most important crop.
	hhid is the row number (SN), because the farm ids are not unique (e.g. '1') and some have the name of the farmer.
	Yield is the harvest of the most important crop divided by the area harvested of that crop, for harvests in kg or pounds.
	Yields below 10 kg/ha, legumes above 5000, cereals above 8500 (maize 12000) and root crops above 60000 kg/ha are missing: the units are wrong.
	Zero harvests, and fields above 100 ha, are missing.
	Fertilizer rates are for a single product in kg, divided by the size of the field. Above 1000 kg/ha they are missing.
	In columns with 'y' and 'n', 'N' is a missing answer.
	Fields without other crops are taken as sole crops.
	The gender of the head of the household is 0 for all farms and was not used. The age is that of the head.
	Farm 804 was removed; it is the same farm as 636, with the same answers.
	Districts are from the farm ids. One farm with country Uganda is in Kersa, Ethiopia.
	Farms without coordinates have the centre of the district (GADM 4.1), if it is known. NigBor is the south of Borno.
	Interview dates after 2016 are missing, because the clock of the tablet was wrong.
	Livestock is in the long table. More than 100 cattle and more than 200 sheep or pigs were removed.
	NOT PROCESSED
	weights, inputs and dates of the trial plots: there is no plot size; use 7e5e-c521 where possible
	harvests in bags, bunches or other units: the weight of a bag is not given
	fields with crop 'other'
	severity of drought, pests and diseases in the trial, income ranking, wealth class, labour, opinions
"

	uri <- "doi:10.25502/ejjm-hq60"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		related_to = "overlaps:doi_10.25502_7e5e-c521",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "data_table.csv"]
	r <- read.csv(f, na.strings = c("", "NA"))

	# districts, from the farm ids. Coordinates are for farms without GPS
	geo <- read.csv(text = "
pattern,country,adm1,adm2,lat,lon,uncertainty
ada-goba|adap-goba,Ethiopia,Oromia,Bale,6.86,39.92,41000
agarfa,Ethiopia,Oromia,Bale,7.32,39.77,36000
sinana,Ethiopia,Oromia,Bale,7.12,40.13,32000
dibate,Ethiopia,Benshangul-Gumaz,Metekel,10.45,36.22,52000
mandura,Ethiopia,Benshangul-Gumaz,Metekel,11.01,36.28,34000
^pawe|^pawi|^pwae,Ethiopia,Benshangul-Gumaz,Metekel,11.3,36.42,22000
jawi,Ethiopia,Amhara,Agew Awi,11.71,36.41,69000
damot|d/gale|soddo,Ethiopia,\"Southern Nations, Nationalities\",Wolayita,,,
adap-adea|adap-gimb,Ethiopia,Oromia,Misraq Shewa,,,
tir?o *af|kersa,Ethiopia,Oromia,Jimma,7.97,37.26,26000
^tma,Tanzania,Kilimanjaro,,,,
^tla,Tanzania,Tanga,Lushoto,,,
gha?[ /]*(bam|baw|bin),Ghana,Upper East,,,,
gwer.east,Nigeria,Benue,Gwer East,7.36,8.42,50000
gwer|gwar|b war west,Nigeria,Benue,Gwer West,7.63,8.22,32000
konshisha,Nigeria,Benue,Konshisha,7.03,8.66,41000
/gbk/,Nigeria,Benue,Gboko,7.32,8.86,36000
/mkd/,Nigeria,Benue,Makurdi,7.7,8.54,19000
nigbor,Nigeria,Borno,,10.5,12.1,60000
ug-?bug,Uganda,Bugiri,,0.43,33.79,75000
ug-?kib,Uganda,Pallisa,Kibuku,1.06,33.8,20000
ug-?pal,Uganda,Pallisa,,1.23,33.66,31000
ugaapa,Uganda,Apac,,,,
ugakol,Uganda,Apac,Kole,2.3,32.77,27000
ugaoya,Uganda,Apac,Oyam,2.37,32.49,41000
ugakab,Uganda,Kabale,,-1.18,29.87,28000
ugakan,Uganda,Kanungu,,,,
ugaa?kis,Uganda,Kisoro,,-1.22,29.68,25000
ugarak,Uganda,Rakai,,,,
bean-ug,Uganda,Kapchorwa,,,,
")
	farm <- tolower(ifelse(r$farm_id %in% "NOT_KNOWN", r$farm_id_correction, r$farm_id))
	k <- sapply(geo$pattern, \(p) grepl(p, farm))
	k <- apply(k, 1, \(i) which(i)[1])
	geo[geo == ""] <- NA
	lat <- r$gps_homestead_device_latitude_decimal_degrees

	country <- ifelse(is.na(k), carobiner::fix_name(r$country, "title"), geo$country[k])
	d1 <- data.frame(
		hhid = as.character(r$SN),
		country = country,
		adm1 = geo$adm1[k],
		adm2 = geo$adm2[k],
		location = carobiner::fix_name(r$place, "title"),
		latitude = ifelse(is.na(lat), geo$lat[k], lat),
		longitude = ifelse(is.na(lat), geo$lon[k], r$gps_homestead_device_longitude_decimal_degrees),
		elevation = r$gps_homestead_device_altitude_m,
		geo_uncertainty = ifelse(is.na(lat), geo$uncertainty[k], 8000),
		geo_from_source = !is.na(lat),
		interview_date = as.character(as.Date(r$start, "%m/%d/%Y")),
		is_head = r$farmer_hh_head == "y",
		age = r$hh_head_age_years,
		education = carobiner::replace_values(r$education_hh_head_highest_level, c("primary", "secondary", "post_secondary", "university"),
			c("primary school", "secondary school", "tertiary", "tertiary"), must_have = FALSE),
		hh_child_18 = r$no_females_0_16_yrs_nr + r$no_males_0_16_yrs_nr,
		hh_adult_women = r$no_females_17_35_yrs_nr + r$no_females_36_60_yrs_nr,
		hh_adult_men = r$no_males_17_35_yrs_nr + r$no_males_36_60_yrs_nr,
		hh_elders = r$no_females_over_60_yrs_nr + r$no_males_over_60_yrs_nr,
		hh_size = r$no_hh_members_nr,
		food_shortage_months = gsub(" ", ";", r$months_food_shortage)
	)
	d1$geo_source <- ifelse(d1$geo_from_source | is.na(d1$latitude), NA, "GADM 4.1")
	d1$geo_from_source[is.na(d1$latitude)] <- NA
	d1$geo_uncertainty[is.na(d1$latitude)] <- NA
	d1$interview_date[which(d1$interview_date > "2016-12-31")] <- NA
	d1$is_head[r$farmer_hh_head %in% "N"] <- NA
	d1$age[which(!d1$is_head | d1$age < 15)] <- NA
	d1$education[which(d1$education == "other")] <- NA
	d1$hh_size[which(d1$hh_size == 0 | d1$hh_size > 50)] <- NA
	ha <- c(hectare = 1, acre = 0.4047, meter_squared = 0.0001)
	d1$farmland <- r$farm_size_ha * ha[r$farm_size_unit]
	d1$farmland[which(d1$farmland == 0 | d1$farmland > 100)] <- NA

	# one record per field
	d <- lapply(1:4, \(i) {
		v <- r[grep(paste0("field_", i), names(r))]
		names(v) <- gsub(paste0("_field_", i), "", names(v))
		data.frame(
			hhid = as.character(r$SN),
			field_id = as.character(i),
			crop = v$X1st_crop,
			intercrops = if (i < 4) v$other_crops else NA,
			# field 4 only has the area harvested
			area = if (i < 4) v$area * ha[v$area_unit] else v$area_harvested_most_important_crop * ha[v$unit_area],
			harvested = v$area_harvested_most_important_crop * ha[v$unit_area],
			harvest = v$amount_harvested_most_important_crop * c(kg = 1, pounds = 0.4536)[v$unit_amount],
			variety_type = v$variety_crop_1,
			seed_source = if (i < 4) v$seed_source else r$d_10_0_4_1,
			soil_quality = if (i < 4) v$perceived_fertility else NA,
			fertilizer_type = v$type_of_mineral_fertilizer,
			amount = v$amount_of_mineral_fertilizer,
			unit = v$unit_amount_fertilizer,
			OM_used = v$organic_inputs,
			pesticide_used = v$pesticides,
			# the herbicides are in fields 5 to 8
			herbicide_used = r[[paste0("pesticides_field_", i + 4)]],
			residue_use = v$crop_residues
		)
	})
	d <- do.call(rbind, d)
	d <- d[!is.na(d$crop) & d$crop != "other", ]
	# same farm and answers as 636
	d <- d[d$hhid != "804", ]

	for (i in c("OM_used", "pesticide_used", "herbicide_used")) d[[i]] <- c(y = TRUE, n = FALSE)[d[[i]]]
	for (i in c("crop", "intercrops")) {
		x <- gsub("irish_potato", "potato", gsub("sweet_potato", "sweetpotato", gsub("soya_?bean", "soybean", d[[i]])))
		x <- gsub("bush_bean|climbing_bean", "common_bean", gsub("green_gram", "mung_bean", gsub("vegetables", "vegetable", gsub("bambara_bean", "bambara_groundnut", gsub("ensete", "enset", x)))))
		d[[i]] <- gsub("_", " ", gsub(" ", ";", gsub("other", "unknown", x)))
	}
	d$intercrops[is.na(d$intercrops)] <- "none"

	d$field_size <- ifelse(d$area > 0 & d$area <= 100, d$area, NA)
	d$yield <- ifelse(d$harvested > 0 & d$harvest > 0, d$harvest / d$harvested, NA)
	legume <- d$crop %in% c("common bean", "soybean", "groundnut", "cowpea", "chickpea", "faba bean", "mung bean", "bambara groundnut", "sunflower")
	cereal <- d$crop %in% c("sorghum", "millet", "teff", "rice")
	high <- ifelse(legume, 5000, ifelse(cereal, 8500, ifelse(d$crop == "maize", 12000, 60000)))
	d$yield[which(d$yield < 10 | d$yield > high)] <- NA
	part <- c(groundnut = "pod", potato = "tubers", yam = "tubers", sweetpotato = "roots", cassava = "roots", banana = "fruit",
		maize = "grain", rice = "grain", sorghum = "grain", millet = "grain", teff = "grain")
	d$yield_part <- ifelse(is.na(d$yield), NA, ifelse(d$crop %in% names(part), part[d$crop], "seed"))
	d$yield_part[d$crop == "vegetable"] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	d$variety_type <- gsub("local", "landrace", d$variety_type)
	d$seed_source <- carobiner::replace_values(d$seed_source, c("bought_dealer", "bought_market", "given"), c("agro-dealer", "market", "gift"), must_have = FALSE)
	d$soil_quality <- gsub("good", "fertile", d$soil_quality)
	d$residue_use <- gsub("_", " ", gsub(" ", ";", d$residue_use))
	d$residue_use <- gsub("nothing", "none", d$residue_use)

	x <- gsub(" None|None ", "", d$fertilizer_type)
	x <- gsub("other", "unknown", gsub("None", "none", gsub("Urea", "urea", x)))
	d$fertilizer_type <- gsub(" ", ";", x)
	none <- d$fertilizer_type %in% "none"
	d$fertilizer_used <- d$fertilizer_type != "none"
	d$fertilizer_amount <- ifelse(d$unit %in% "kg" & d$amount > 0 & !grepl(";", d$fertilizer_type), d$amount / d$field_size, NA)
	d$fertilizer_amount[none] <- 0
	d$fertilizer_amount[which(d$fertilizer_amount > 1000)] <- NA
	# fractions of N, P and K. The grade of NPK is not known
	p <- data.frame(fertilizer_type = c("none", "DAP", "urea", "SSP", "TSP", "CAN"),
		N = c(0, 0.18, 0.46, 0, 0, 0.26), P = c(0, 0.201, 0, 0.0874, 0.1923, 0))
	k <- match(d$fertilizer_type, p$fertilizer_type)
	d$N_fertilizer <- d$fertilizer_amount * p$N[k]
	d$P_fertilizer <- d$fertilizer_amount * p$P[k]
	d$K_fertilizer <- ifelse(is.na(k), NA, 0)
	d[c("area", "harvested", "harvest", "amount", "unit")] <- NULL

	# livestock (long table)
	x <- c(cattle = "no_cattle_nr", sheep = "no_sheep_nr", pig = "no_pigs_nr", poultry = "no_poutry_nr", donkey = "no_donkey_odk_nr")
	dlong <- lapply(names(x), \(i) data.frame(hhid = as.character(r$SN), animal = i, heads = r[[x[i]]]))
	dlong <- do.call(rbind, dlong)
	dlong <- dlong[!is.na(dlong$heads) & dlong$heads <= ifelse(dlong$animal == "cattle", 100, 200) & dlong$hhid %in% d$hhid, ]

	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d$planting_date <- "2015"
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
