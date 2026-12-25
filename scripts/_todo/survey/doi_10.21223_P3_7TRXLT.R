# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop (ha)
# crop_sold: did the household sell (some of) the crop?
# survey_group: "intervention" (household received OFSP vines from the project) or "control" (household in another village of the same district)

carob_script <- function(path) {

"
Dataset for: Nutritious Orange-Fleshed Sweetpotato (OFSP) For Niassa - Endline Household Survey
"

issues <- "
	A bag of sweetpotato is taken to be 60 kg, as in the bag columns of the data. The median OFSP yield is then higher than the mean in the report (8.8 and 10.5 t/ha). Keep?
	Harvest is what was eaten, sold and given away; it does not include losses and unharvested roots.
"

notes <- "
	Households of 2016 can not be linked to the baseline survey of 2013 (doi:10.21223/P3/SL0ALD); it is another sample and the numbers are not the same.
	Yield is only available for orange-fleshed sweetpotato (OFSP). For the other crops only the area was recorded.
	The area with OFSP is in the data in three ways that differ by a factor 10 for a quarter of the households. A value is used if two of them agree; otherwise there is no yield.
	Crop areas below 1 'm2' are in ha (0.25 is 2500 m2); this was confirmed with the total area of sweetpotato.
	Yield is NA if the area is below 20 m2, and if it is below 100 kg/ha or above 60 t/ha.
	Coordinates are stored as degrees, minutes and thousandths of minutes, sometimes with latitude and longitude switched. Outliers were replaced with the median of the community.
	The 'feijoes' are taken to be common bean and 'ervilha' to be pea. Unspecified 'other' crops were removed.
	NOT PROCESSED: months of planting other than the main month; months of sales and consumption; root storage; criteria for variety selection.
	NOT PROCESSED: food consumption, diet diversity and vitamin A files. Livestock, vine source and conservation, and interview date are in the questionnaire but not in the data.
"

	uri <- "doi:10.21223/P3/7TRXLT"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = "Nutritious OFSP for Niassa",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "A01 to A23 HH Demographic Data.sav"]
	f2 <- ff[basename(ff) == "B02c_Production culture_.sav"]
	f3 <- ff[basename(ff) == "B02c-B042-Crop_Area.sav"]
	f4 <- ff[basename(ff) == "B09_Name_of_Varieties_per_HHs.sav"]

	# households
	r1 <- haven::as_factor(haven::read_sav(f1))
	# area by crop
	r2 <- haven::as_factor(haven::read_sav(f2))
	# land, and area, harvest, use and sale of sweetpotato
	r3 <- haven::zap_labels(haven::read_sav(f3))
	# varieties
	r4 <- haven::as_factor(haven::read_sav(f4))

### households
	# the coordinates are DDMMmmm. In some records the column "lat" has the latitude, but in most it has the longitude (34 to 37 degrees)
	switched <- r1$lat < r1$logi
	lat <- ifelse(switched, r1$lat, r1$logi)
	lon <- ifelse(switched, r1$logi, r1$lat)

	d1 <- data.frame(
		hhid = as.character(r1$hh_id_new),
		country = "Mozambique",
		adm1 = "Niassa",
		adm2 = trimws(as.character(r1$Districts)),
		adm3 = carobiner::fix_name(trimws(as.character(r1$Post)), "title"),
		location = sub(" Sede$", "", carobiner::fix_name(gsub("-", " ", trimws(as.character(r1$Community))), "title")),
		site = carobiner::fix_name(trimws(as.character(r1$Village)), "title"),
		latitude = -(lat %/% 100000 + (lat %% 100000) / 60000),
		longitude = lon %/% 100000 + (lon %% 100000) / 60000,
		# Niassa is between 400 (Lake Malawi: 474) and 1850 m
		elevation = ifelse(r1$alt < 400 | r1$alt > 1850, NA, r1$alt),
		survey_group = c("Control Area"="control", "Intervention Area"="intervention")[as.character(r1$hh_type_st)],
		sex = c("male", "female")[r1$gender_hh_head],
		age = r1$age_hh_head,
		# from the questionnaire
		education = c("illiterate", "literate", "primary, first level", "basic", "secondary", "tertiary")[r1$education_hh_head + 1],
		hh_size = r1$nr_hh_member,
		hh_child_5 = r1$nr_children_less_5_month + r1$nr_children_between_6_23_month + r1$nr_children_between_24_59_month,
		hh_elders = r1$nr_hh_member_more_than_65_years,
		cooperative_member = r1$farmer_assoc_membership == "Sim"
	)
	d1$hh_child_5[which(d1$hh_child_5 >= d1$hh_size)] <- NA
	d1$hh_elders[which(d1$hh_elders > d1$hh_size)] <- NA

	# outside Niassa
	out <- which(d1$latitude < -15.6 | d1$latitude > -11.4 | d1$longitude < 34.6 | d1$longitude > 38.5)
	d1$latitude[out] <- d1$longitude[out] <- NA
	# Median by community, to replace coordinates that are far away from the rest
	geo <- aggregate(cbind(glat=latitude, glon=longitude) ~ adm2 + location, d1, median)
	d1 <- merge(d1, geo, by=c("adm2", "location"), all.x=TRUE)
	bad <- is.na(d1$latitude) | is.na(d1$longitude) | abs(d1$latitude - d1$glat) > 0.25 | abs(d1$longitude - d1$glon) > 0.25
	d1$geo_from_source <- !bad
	d1$latitude <- ifelse(bad, d1$glat, d1$latitude)
	d1$longitude <- ifelse(bad, d1$glon, d1$longitude)
	d1$geo_uncertainty <- ifelse(bad, 10000, 100)
	d1$geo_source <- ifelse(bad, "median of the GPS coordinates in the community", "GPS")
	d1$glat <- d1$glon <- NULL

	d3 <- data.frame(
		hhid = as.character(r3$hh_id_new),
		farmland = r3$total_area_availablem2 / 10000,
		cropland_used = r3$total_area_used_2015m2 / 10000
	)
	d1 <- merge(d1, d3, by="hhid", all.x=TRUE)

### area by crop
	crops <- c(Milho="maize", Arroz="rice", Feijoes="common bean", BDPA="OFSP", "Outra BD"="sweetpotato", Mandioca="cassava", Amendoim="groundnut", Frutas="fruit", Mapira="sorghum",
		Gergelim="sesame", Banana="banana", Tabaco="tobacco", Ervilha="pea", Algodao="cotton", "Batata-reno"="potato", Horticolas="vegetable", "Outras horticol"="vegetable")
	d2 <- data.frame(
		hhid = as.character(r2$hh_id_new),
		crop = unname(crops[trimws(as.character(r2$crop_name_1))]),
		crop_area = r2$crop_area_1 * ifelse(r2$crop_area_1 < 1, 1, 0.0001)
	)
	d2 <- d2[!is.na(d2$crop) & !is.na(d2$crop_area), ]
	# the largest farm has 58 ha
	d2$crop_area[d2$crop_area > 58] <- NA
	d2 <- aggregate(crop_area ~ hhid + crop, d2, sum, na.action=na.pass)

### sweetpotato: area, harvest and sales of OFSP
	month <- c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "sete", "out", "nov", "dec")
	# month with the largest area planted (4 classes); the first month if there is more than one
	mainmonth <- function(type) {
		m <- as.matrix(r3[paste0(month, type)])
		ifelse(rowSums(m) == 0, "2015", sprintf("2015-%02d", max.col(m, "first")))
	}
	# a bag was taken to be 60 kg by the authors: quantities in kg were divided by 60 to get the "_bag" variables
	bag <- 60
	d4 <- data.frame(
		hhid = rep(as.character(r3$hh_id_new), 2),
		crop = rep(c("OFSP", "sweetpotato"), each=nrow(r3)),
		area1 = c(r3$planted_area_m2OFSP, r3$planted_area_m2forWFSP) / 10000,
		# total area minus the area with the other type
		area2 = c(r3$total_area_SPm2 - rowSums(cbind(r3$planted_area_m2forWFSP, 0), na.rm=TRUE), r3$total_area_SPm2 - rowSums(cbind(r3$planted_area_m2OFSP, 0), na.rm=TRUE)) / 10000,
		planting_date = c(mainmonth("OP"), mainmonth("WP")),
		production = c(r3$quanty_produced_bag_kg * bag, rep(NA, nrow(r3))),
		crop_amount_sold = c(r3$quanty_sold_supplied_bag * bag, rep(NA, nrow(r3))),
		revenue = c(as.numeric(as.character(r3$price_bag_kgMtbag)), rep(NA, nrow(r3)))
	)
	d4 <- d4[!is.na(d4$area1) | !is.na(d4$production), ]
	d <- merge(d2, d4, by=c("hhid", "crop"), all=TRUE)

	# use the area that is the same in two of the three sources
	same <- function(x, y) !is.na(x) & !is.na(y) & abs(x - y) <= 0.05 * abs(x)
	a13 <- same(d$area1, d$crop_area)
	a23 <- same(d$area2, d$crop_area)
	a12 <- same(d$area1, d$area2)
	sp <- d$crop %in% c("OFSP", "sweetpotato")
	d$crop_area <- ifelse(!sp | a13 | a23, d$crop_area, ifelse(a12 | is.na(d$crop_area), d$area1, d$crop_area))
	certain <- a13 | a23 | a12
	d$yield <- ifelse(certain, d$production / d$crop_area, NA)
	d$yield[which(d$crop_area < 0.002 | d$yield < 100 | d$yield > 60000)] <- NA
	d$yield_part <- ifelse(is.na(d$yield), NA, "roots")
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	d$crop_price <- d$revenue / d$crop_amount_sold
	# total sales were entered twice in a few cases
	d$crop_price[which(d$crop_price < 0.5 | d$crop_price > 50)] <- NA
	d$currency <- ifelse(is.na(d$crop_price), NA, "MZN")
	d$crop_sold <- ifelse(is.na(d$production), NA, !is.na(d$crop_amount_sold))
	d$planting_date[is.na(d$planting_date)] <- "2015"
	d$variety_type <- c(OFSP="OFSP", sweetpotato="non-OFSP")[d$crop]
	d$area1 <- d$area2 <- d$production <- d$revenue <- NULL

### varieties of OFSP, in order of importance
	d5 <- data.frame(
		hhid = as.character(r4$hh_id_new),
		variety = trimws(as.character(r4$ofsp_produced_importance_ranl))
	)
	d5$variety[d5$variety == "Outra"] <- "other"
	d5 <- d5[!is.na(d5$variety) & d5$variety != "Nao Sabe", ]
	d5 <- aggregate(variety ~ hhid, d5, \(x) paste(unique(x), collapse=";"))
	d5$crop <- "OFSP"
	d <- merge(d, d5, by=c("hhid", "crop"), all.x=TRUE)
	d$crop[d$crop == "OFSP"] <- "sweetpotato"

	d <- merge(d1, d, by="hhid")

	d$survey_year <- 2016L
	# the households are the unit of the survey; there are no trials
	d$trial_id <- "Niassa_endline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
