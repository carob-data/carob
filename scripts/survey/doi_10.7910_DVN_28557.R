# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# slope_class: slope of the parcel as a class (flat, gentle slope, moderate slope, steep slope, terraced, depression)

carob_script <- function(path) {

"
Malawi Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Baseline Evaluation Survey

As part of the US government's Feed the Future initiative that aims to address global hunger and food security issues in sub-Saharan Africa, the US Agency for International Development is supporting three multi-stakeholder agricultural research projects under Africa Research In Sustainable Intensification for the Next Generation (Africa RISING - AR) program. The overall aim of the program is to transform agricultural systems through sustainable intensification projects in Ghana, Tanzania, Malawi, Ethiopia and (potentially) Zambia. In Malawi, the project (led by IITA) will be supporting cereal-based Farming Systems. The International Food Policy Research Institute (IFPRI) leads the monitoring and evaluation (M&E) activities of the AR program. As part of the M&E activities in Malawi, IFPRI contracted Invest in Knowledge Initiative (IKI) to conduct baseline household and community surveys in Ntcheu and Dedza districts. The main objective of this survey is to collect high-quality baseline household data to support the M&E activities of the AR program in Malawi.
"

issues <- "
	Harvest and seed amounts in kilogram, gram, 50 kg bag and 90 kg bag are converted directly. Amounts in ox-cart, bucket/tin, cane/basket and bale are converted with the factors of the Malawi Integrated Household Survey for the Central region (ihs_seasonalcropconversion_factor_2020.csv, World Bank, dataset doi:10.48529/j88n-m216). With these factors the yield is NA for 24% of the crop records (11% for maize; it was about 40% without them). These factors are not from this survey, and their use rests on assumptions: (1) grain and pulses were reported shelled (an ox-cart of maize is 468 kg shelled; the file gives 388 and 682 kg for unshelled maize in two survey rounds); (2) 'Bucket/Tin' is the large pail (16.7 kg of maize; the medium pail is 8 kg and the small pail 5.3 kg); (3) 'Cane/Basket' is the basket (dengu), which only has factors for sweet potato, potato, okra and tomato; (4) the region of the file with code 2 is the Central region, where Dedza and Ntcheu are. The file has crop codes without names; the names were taken from the value labels of the crop code (ag_g0b) in AG_MOD_G_13.dta of the Malawi IHPS (dataset doi:10.48529/4q9f-2288): 1 maize local, 5 tobacco burley, 11 groundnut chalimbana, 17 rice local, 27 ground bean, 28 sweet potato, 29 potato, 31 finger millet, 32 sorghum, 34 beans, 35 soyabean, 36 pigeonpea, 37 cotton, 39 sugar cane, 43 okra, 44 tomato, 45 onion, 46 pea. The same file labels condition 1 as shelled, 2 as unshelled and 3 as not applicable. There is no factor for cowpea or for vegetables in baskets, and none for plate, cup, heap or 'other'; these are NA. Fertilizer and manure in local units are NA. The old version of this script used weights without a source (for example 0.14 kg for a basket and 0.32 kg for a plate); these were removed.
	Areas in 'football field' or 'other' units are NA. Crop areas larger than 20 ha (9 records, up to 177 ha) were set to NA.
	Extreme values remain: small areas with large harvests give very high yields (1% of the maize yields are above 26 t/ha; the 43 records with less than 10 m2 have a median yield of 35 t/ha); kept as reported.
	The old version of this script joined plots by parcel number only and ignored the plot number within the parcel, so plot data (tillage, manure) and inputs could come from another plot. It also summed the areas and harvests of plots within a parcel.
	The grades of the compound fertilizers are not reported; N_fertilizer, P_fertilizer and K_fertilizer are only computed for urea, CAN and no fertilizer. 'A combination' of fertilizers is 'unknown'.
	The amounts sold and the stover harvested are reported for the household, season and crop, not for a plot. They are only used (yield_marketable, fwy_residue, crop_price) if the household grew the crop on one plot in that season.
	20 households are in villages that are not in the community file and have no coordinates.
	The amounts of organic matter are reported for the plot and not for the crop. For plots with more than one crop record, OM_amount are the plot total divided by the area of the plot, that is the average rate over the whole plot. The area of the plot is computed from the area of each crop and the percentage of the plot it covers; if that percentage is missing they are NA. The old version of this script divided the plot total by the area of each crop.
"

notes <- "
	One record for each household, season, parcel, plot and crop (section G1), joined with inputs (G2) by the same key, with plot data (F) by household, season, parcel and plot, with parcel data (E) by household and parcel, and with sales (H) by household, season and crop.
	field_size is the area planted with the crop (ha). farmland and farmland_owned are the sums of the parcels of the household.
	The coordinates and elevation are those of the community (001_com_sec_a1.dta), joined by district, EPA, section and village.
	The rainy season is October 2012 to May 2013; the dry (dimba) season is June to September 2012.
	sex, age and education are those of the household head; hh_size is the number of persons in the roster.
	Not processed: the community modules and the household modules on labour, livestock, income, food security and anthropometry (sections C, D, G3, I to V).
"

	uri <- "doi:10.7910/DVN/28557"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=8,
		data_organization = "IFPRI",
		publication = NA,
		project = "Africa RISING",
		carob_date = "2026-03-30",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70,
		carob_LLM = "Claude Opus 5.6"
	)

	rd <- function(f) carobiner::read.dta(ff[basename(ff) == f])
	r1 <- rd("001_com_sec_a1.dta")
	r2 <- rd("001_sec_a.dta")
	r4 <- rd("002_sec_b.dta")
	r10 <- rd("005_sec_e.dta")
	r12 <- rd("006_sec_f.dta")
	r14 <- rd("007_sec_g1_1to10.dta")
	r16 <- rd("008_sec_g2_1to14.dta")
	r22 <- rd("011_sec_h.dta")

	# kg per unit; units without a documented weight are not used
	kg <- c(Kilogram = 1, Gram = 0.001, `50kg minibag` = 50, `90kg maxibag` = 90)
	ha <- c(Acre = 0.404686, Hectare = 1, M2 = 0.0001)

	# kg per local unit, by crop, for the Central region. Source: Malawi Integrated Household Survey,
	# ihs_seasonalcropconversion_factor_2020.csv (World Bank, in dataset doi:10.48529/j88n-m216).
	# Crop codes and conditions of that file: value labels of ag_g0b and ag_g13c in AG_MOD_G_13.dta (doi:10.48529/4q9f-2288).
	# Assumptions: grain and pulses are shelled; Bucket/Tin is the large pail; Cane/Basket is the basket (dengu)
	ihs <- data.frame(
		crop = c("maize", "sweet potato", "irish potato", "sugar cane",
			"maize", "groundnut", "rice", "bambara nuts", "sweet potato", "irish potato", "finger millet", "sorghum",
			"bean", "soybean", "pigeonpea", "okra", "tomatoes", "onion", "peas",
			"sweet potato", "irish potato", "okra", "tomatoes", "tobacco", "cotton"),
		unit = c(rep("Ox-cart", 4), rep("Bucket/Tin", 15), rep("Cane/Basket", 4), rep("Bale", 2)),
		kg = c(468, 365.4, 358, 610,
			16.68, 13.7, 17.35, 16.5, 15.2, 15.57, 17.09, 16.2,
			16.75, 16.1, 17.08, 9.78, 14.76, 13.68, 8.9,
			9.9, 8.77, 6.88, 7.83, 100, 80)
	)
	crop_unit <- paste(ihs$crop, ihs$unit)

### crop area and harvest (G1)
	harv <- r14$g1_7a * kg[as.character(r14$g1_7b)]
	i <- match(paste(tolower(trimws(as.character(r14$g1_4))), r14$g1_7b), crop_unit)
	j <- which(!is.na(i))
	harv[j] <- r14$g1_7a[j] * ihs$kg[i[j]]
	d <- data.frame(
		hhid = as.character(r14$hhid),
		ssn = as.character(r14$g1_1),
		parcel = r14$g1_2,
		plot = r14$g1_3,
		crop = tolower(trimws(as.character(r14$g1_4))),
		field_size = r14$g1_6a * ha[as.character(r14$g1_6b)],
		pct = r14$g1_6c,
		harv_kg = harv
	)
	d <- d[!is.na(d$crop), ]
	d$field_size[which(d$field_size > 20)] <- NA
	keys <- c("hhid", "ssn", "parcel", "plot", "crop")
	# 47 records have the same household, season, parcel, plot and crop as another record
	d <- d[!duplicated(d[, keys]), ]

### seed and fertilizer (G2)
	seed <- cbind(
		r16$g2_5a * kg[as.character(r16$g2_5b)],
		r16$g2_6a * kg[as.character(r16$g2_6b)],
		r16$g2_7a * kg[as.character(r16$g2_7b)],
		r16$g2_8a * kg[as.character(r16$g2_8b)]
	)
	# seed in Bucket/Tin
	crop16 <- tolower(trimws(as.character(r16$g2_4)))
	pail <- ihs$kg[match(paste(crop16, "Bucket/Tin"), crop_unit)]
	seed[, 1] <- ifelse(r16$g2_5b == "Bucket/Tin" & !is.na(r16$g2_5b), r16$g2_5a * pail, seed[, 1])
	seed[, 2] <- ifelse(r16$g2_6b == "Bucket/Tin" & !is.na(r16$g2_6b), r16$g2_6a * pail, seed[, 2])
	seed[, 3] <- ifelse(r16$g2_7b == "Bucket/Tin" & !is.na(r16$g2_7b), r16$g2_7a * pail, seed[, 3])
	seed[, 4] <- ifelse(r16$g2_8b == "Bucket/Tin" & !is.na(r16$g2_8b), r16$g2_8a * pail, seed[, 4])
	qty <- cbind(r16$g2_5a, r16$g2_6a, r16$g2_7a, r16$g2_8a)
	# NA if any of the amounts used has a unit that cannot be converted
	seed[is.na(qty) | qty == 0] <- 0
	seed_kg <- rowSums(seed)
	seed_kg[which(rowSums(qty, na.rm=TRUE) == 0)] <- NA
	src <- c("saved", "gift or barter", "purchased local", "purchased improved")
	used <- !is.na(qty) & qty > 0

	x <- data.frame(
		hhid = as.character(r16$hhid),
		ssn = as.character(r16$g2_1),
		parcel = r16$g2_2,
		plot = r16$g2_3,
		crop = tolower(trimws(as.character(r16$g2_4))),
		seed_kg = seed_kg,
		seed_source = apply(used, 1, function(u) if (any(u)) paste(src[u], collapse = ";") else NA),
		fertilizer_type = c("urea", "NPK", "D-compound", "S-compound", "DSP", "CAN", "unknown", "unknown", "none")[
			match(as.character(r16$g2_11), c("Urea", "NPK", "D. Compound", "S. Compound", "Super D", "CAN", "Other", "A combination", "None"))],
		fert_kg = r16$g2_13a * kg[as.character(r16$g2_13b)],
		fert_value = r16$g2_13c,
		pest_value = r16$g2_9
	)
	x$fert_kg[which(x$fertilizer_type == "none")] <- 0
	x <- x[!duplicated(x[, keys]), ]
	d <- merge(d, x, by = keys, all.x = TRUE)

### tillage and organic matter (F)
	# the seasons in F are labelled by their months
	x <- data.frame(
		hhid = as.character(r12$hhid),
		ssn = ifelse(grepl("^2013", r12$f1), "Rainy season", "Dry (dimba) season"),
		parcel = r12$f2a,
		plot = r12$f3,
		land_prep_method = c("minimum tillage", "hoeing", "ploughing", "ploughing", "ploughing", "ploughing", "basins", "ridge tillage")[
			match(as.character(r12$f6a), c("Zero/minimum tillage", "Hand hoe", "Animal, mouldboard plough", "Animal, disc plough",
				"Tractor, mouldboard plough", "Tractor, disc plough", "Planting pits", "Ridge tillage"))],
		manure_kg = r12$f9a * kg[as.character(r12$f9b)],
		manure_q = r12$f9a,
		om_other = as.character(r12$f12a)
	)
	x$manure_kg[which(x$manure_q == 0)] <- 0
	other <- !is.na(x$om_other) & x$om_other != "None"
	x$OM_used <- x$manure_q > 0 | other
	x$OM_type <- ifelse(x$manure_q > 0 & other, "farmyard manure;unknown", ifelse(x$manure_q > 0, "farmyard manure", ifelse(other, "unknown", "none")))
	x <- x[!duplicated(x[, c("hhid", "ssn", "parcel", "plot")]), c("hhid", "ssn", "parcel", "plot", "land_prep_method", "manure_kg", "OM_used", "OM_type")]
	d <- merge(d, x, by = c("hhid", "ssn", "parcel", "plot"), all.x = TRUE)

### parcels (E)
	x <- data.frame(
		hhid = as.character(r10$hhid),
		parcel = r10$parcelid,
		parcel_ha = r10$e3a * ha[as.character(r10$e3b)],
		owned = r10$e4 == "Yes",
		water_rainy = as.character(r10$e10a),
		water_dry = as.character(r10$e10b),
		soil_texture = c("clay", "loam", "sand", "sandy loam", "silt")[match(as.character(r10$e13), c("Clay", "Loam", "Sand", "Sand/loam", "Silt"))],
		soil_color = tolower(as.character(r10$e15)),
		slope_class = sub("gentile", "gentle", tolower(as.character(r10$e16)))
	)
	x <- x[!duplicated(x[, c("hhid", "parcel")]), ]
	farm <- aggregate(x$parcel_ha, x["hhid"], sum)
	names(farm)[2] <- "farmland"
	own <- aggregate(ifelse(x$owned, x$parcel_ha, 0), x["hhid"], sum)
	names(own)[2] <- "farmland_owned"
	x$parcel_ha <- x$owned <- NULL
	d <- merge(d, x, by = c("hhid", "parcel"), all.x = TRUE)
	d <- merge(d, farm, by = "hhid", all.x = TRUE)
	d <- merge(d, own, by = "hhid", all.x = TRUE)
	water <- ifelse(d$ssn == "Rainy season", d$water_rainy, d$water_dry)
	d$irrigated <- grepl("irrigation|Multiple", water)
	d$irrigated[is.na(water) | water == "Other"] <- NA
	d$water_rainy <- d$water_dry <- NULL

### stover and sales (H), per household, season and crop
	sale_kg <- kg[as.character(r22$h15b)]
	x <- data.frame(
		hhid = as.character(r22$hhid),
		ssn = as.character(r22$h1),
		crop = tolower(trimws(as.character(r22$h2))),
		stover_kg = r22$h6a * kg[as.character(r22$h6b)],
		sold_kg = r22$h15a * sale_kg,
		crop_price = r22$h16 / sale_kg
	)
	x$crop_price[which(x$crop_price == 0)] <- NA
	x <- x[!duplicated(x[, c("hhid", "ssn", "crop")]), ]
	d <- merge(d, x, by = c("hhid", "ssn", "crop"), all.x = TRUE)
	# only use the household totals if there is one plot with the crop
	k <- paste(d$hhid, d$ssn, d$crop)
	many <- k %in% k[duplicated(k)]
	d$stover_kg[many] <- NA
	d$sold_kg[many] <- NA

	# organic matter are reported for the plot; if the plot has more than one crop record, they are divided by the area of the plot
	k <- paste(d$hhid, d$ssn, d$parcel, d$plot)
	shared <- k %in% k[duplicated(k)]
	# plot area = area of the crop / fraction of the plot with the crop; the largest value of the crops on the plot
	plot_ha <- d$field_size / (d$pct / 100)
	plot_ha[which(d$pct <= 0 | d$pct > 100)] <- NA
	plot_ha[is.na(plot_ha)] <- -1
	plot_ha <- as.vector(tapply(plot_ha, k, function(v) if (any(v < 0)) NA else max(v))[k])
	# area to divide the inputs of the plot by
	input_ha <- ifelse(shared, plot_ha, d$field_size)
### per ha
	d$yield <- d$harv_kg / d$field_size
	d$seed_rate <- d$seed_kg / d$field_size
	d$fertilizer_amount <- d$fert_kg / d$field_size
	d$fertilizer_cost <- d$fert_value / d$field_size
	d$pesticide_cost <- d$pest_value / d$field_size
	d$OM_amount <- d$manure_kg / input_ha
	d$fwy_residue <- d$stover_kg / d$field_size
	d$yield_marketable <- d$sold_kg / d$field_size
	Ncontent <- c(urea = 0.46, CAN = 0.26, none = 0)
	d$N_fertilizer <- d$fertilizer_amount * Ncontent[d$fertilizer_type]
	d$P_fertilizer <- d$K_fertilizer <- ifelse(is.na(d$N_fertilizer), NA, 0)
	d$harv_kg <- d$seed_kg <- d$fert_kg <- d$fert_value <- d$pest_value <- d$manure_kg <- d$stover_kg <- d$sold_kg <- d$pct <- NULL

### household
	x <- data.frame(
		hhid = as.character(r2$hhid),
		adm1 = as.character(r2$a1),
		adm2 = as.character(r2$a2),
		adm3 = as.character(r2$a3),
		location = as.character(r2$a4),
		interview_date = as.character(r2$a10a)
	)
	com <- data.frame(
		adm1 = as.character(r1$ca1),
		adm2 = as.character(r1$ca2),
		adm3 = as.character(r1$ca3),
		location = as.character(r1$ca4),
		latitude = r1$ca5a,
		longitude = r1$ca5b,
		elevation = r1$ca5c
	)
	x <- merge(x, com, by = c("adm1", "adm2", "adm3", "location"), all.x = TRUE)
	d <- merge(d, x, by = "hhid", all.x = TRUE)

	x <- data.frame(
		hhid = as.character(r4$hhid),
		sex = tolower(as.character(r4$b3)),
		age = r4$b4a,
		education = trimws(as.character(r4$b6))
	)[which(r4$b2 == "Head"), ]
	x <- x[!duplicated(x$hhid), ]
	d <- merge(d, x, by = "hhid", all.x = TRUE)
	x <- as.data.frame(table(hhid = as.character(r4$hhid)), responseName = "hh_size", stringsAsFactors = FALSE)
	d <- merge(d, x, by = "hhid", all.x = TRUE)

### crop names
	d$crop <- carobiner::replace_values(
		d$crop,
		c("amaranthus", "bambara nuts", "bean", "chick-peas", "cow-peas", "cow-peas,", "irish potato",
		  "other crops", "other grains", "other perennial", "other pulses", "other pulses, nuts",
		  "other roots, tubers", "nuts", "other vegetables", "red pepper",
		  "peas", "pigeonpea", "sugar cane", "sweet potato", "tomatoes", "unknown, nuts", "other crops, nuts"),
		c("amaranth", "bambara groundnut", "common bean", "chickpea", "cowpea", "cowpea", "potato",
		  "unknown", "cereal", "unknown", "pulse", "pulse",
		  "root", "groundnut", "vegetable", "chili pepper",
		  "pea", "pigeon pea", "sugarcane", "sweetpotato", "tomato", "groundnut", "groundnut"),
		must_have = FALSE
	)
	d$season <- ifelse(d$ssn == "Rainy season", "wet", "dry")
	d$planting_date <- "2012"

	d$yield_part <- "none"
	d$yield_part[d$crop %in% c("maize", "sorghum", "rice", "millet", "finger millet", "pearl millet", "wheat")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "groundnut", "soybean", "cowpea", "pigeon pea", "chickpea", "bambara groundnut", "pea", "sunflower", "sesame", "pulse")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop %in% c("tomato", "pumpkin", "banana", "mango", "papaya", "avocado", "orange", "pepper", "okra")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "vegetable", "tobacco", "tea")] <- "leaves"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop == "cotton"] <- "lint"

	d$plot_id <- paste(d$parcel, d$plot, sep = "-")
	d$parcel <- d$plot <- d$ssn <- NULL
	d$country <- "Malawi"
	d$currency <- "MWK"
	d$survey_year <- 2013L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- !is.na(d$latitude)
	d$yield_isfresh <- TRUE
	d$trial_id <- "1"

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
