# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Bean technology adoption and its impact on smallholder farmers' productivity, bean consumption; and food security data, Zimbabwe

This data was derived from the 2018 nationwide endline survey of a project that evaluated the adoption and impact of improved bean varieties in Zimbabwe. The country, a PABRA member, was a flagship for a 2014 initiative aimed at enhancing food security and incomes through bean research. The endline survey was implemented as an activity of the flagship initiative funded by Swiss Agency for Development and Cooperation (SDC) and Global Affairs Canada (formerly Canadian International Development Agency [CIDA]) through the Pan-Africa Bean Research Alliance (PABRA)/CIAT and the Southern Africa Bean Research Network (SABRN). The dataset was analyzed to determine the degree of influence project interventions had on bean production, the utilization of promoted technologies, and overall household welfare. Furthermore, the collection aimed to derive lessons on the efficacy and underlying reasons for the outcomes of various interventions.

The data originate from a panel of households established in 2016, enabling a longitudinal analysis that accounts for time-invariant unobservable household characteristics. The dataset includes household, plot, and village-level information organized in modules: 1) Household & Location: (identification, Demographics, assets, and social networks), 2) Agricultural Practices (Bean varieties, cultivation methods, inputs, and harvests), 3) Land holding and utilization, 4) Field level data on bean area, production in previous cropping seasons 5) bean variety identification sample collection, 6) Institutional Access (Credit and agricultural services), 7) Post-Harvest & Markets (Bean utilization and marketing); 8) Non-chemical bean management strategies and post-harvest handling (ICM/IPM); 9) farmer preferences; 10) Food Security (variety Trait preferences and food security indicators) and 11) Income from others/none agriculture to your household. The data are organized into 19 separate files, each of which contains a common unique household identifier (hhid) that can be used to merge them. Additional information was also collected at community level through focus group discussions, used to assess the extent of spillover effects by profiling direct and indirect intervention communities. By collecting data from the same households and communities, we aimed to address potential unobservable effects assumed to be fixed over the three years.
"

issues <- "
	Local harvest/manure units without exact kg weights (20 L bucket, 5 L bucket, crate, ox-cart) are left NA for kg-based rates.
	Some crop plots have small areas paired with large harvests, producing extreme per-ha yields; kept as reported.
	One bean plot reports 200 ha (hhid 605) with NA harvest; kept as reported (999-acre sentinel on hhid 722 set to NA).
"

notes <- "
	Bean field records (Bean fields production and harvest.dta + variety, fertilizer, and input modules) are combined with non-bean crop records from Crops grown.dta, merged with household head demographics and total farmland.
	District centroid coordinates (16 Zimbabwe districts) were assigned externally (geo_from_source = FALSE).
	Dry bean harvest (h04) is mapped to yield with yield_isfresh = FALSE; non-bean crops from Crops grown.dta have yield_isfresh = TRUE.
	Not processed: Bean sale transactions.dta, Bean seed sources for varieties planted.dta, Cropped area-all crops.dta, IPM&ICM management strategies.dta, Labour on bean fields.dta, Off-farm Income.dta, Part E- plot level varieties data.dta, Post harvest handling.dta, Seed types and sources.dta, Trainings attended.dta, ZIMBABWE-2018-HH-IMPACT-SURVEY_an.dta, and formulated pesticide doses in Input use on bean fields.dta (mixed mL/L/g/kg without ai concentration).
"

	uri <- "doi:10.7910/DVN/HU2BLN"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "AGRITEX;DRSS;CIAT",
		publication = NA,
		project = "PABRA",
		carob_date = "2026-02-26",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "Bean fields production and harvest.dta"]
	f4 <- ff[basename(ff) == "Bean variety identification.dta"]
	f5 <- ff[basename(ff) == "chemical fertilizer use.dta"]
	f7 <- ff[basename(ff) == "Crops grown.dta"]
	f8 <- ff[basename(ff) == "HH roster_an.dta"]
	f9 <- ff[basename(ff) == "Input use on bean fields.dta"]
	f12 <- ff[basename(ff) == "Land ownership.dta"]

	r1 <- carobiner::read.dta(f1)
	r4 <- carobiner::read.dta(f4)
	r5 <- carobiner::read.dta(f5)
	r7 <- carobiner::read.dta(f7, encoding = "latin1")
	r8 <- carobiner::read.dta(f8)
	r9 <- carobiner::read.dta(f9)
	r12 <- carobiner::read.dta(f12)

	# Helper to convert metric/bag mass units to kg; unconvertible buckets/crates/ox-carts -> NA
	mass_kg <- function(qty, unit) {
		q <- as.numeric(qty)
		q[!is.na(q) & (q < 0 | q >= 999999)] <- NA_real_
		u <- trimws(as.character(unit))
		w <- ifelse(grepl("^KG$|^Kg$", u), 1,
			ifelse(grepl("Gram", u), 0.001,
			ifelse(grepl("Tin \\(20kg\\)", u), 20,
			ifelse(grepl("Bag \\(50", u), 50,
			ifelse(grepl("Bag \\(90", u), 90,
			ifelse(grepl("^Ton$", u), 1000, NA_real_))))))
		ifelse(!is.na(q) & !is.na(w), q * w, NA_real_)
	}
	area_ha <- function(val, unit) {
		v <- as.numeric(val)
		v[!is.na(v) & (v <= 0 | v == 999)] <- NA_real_
		u <- trimws(as.character(unit))
		ifelse(grepl("Acre", u), v * 0.404686, ifelse(grepl("Hectare", u), v, NA_real_))
	}
	sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
	paste_uniq <- function(x) {
		x <- trimws(as.character(x))
		x <- unique(x[!is.na(x) & nzchar(x)])
		if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
	}

	# Household head demographics and household size (HH roster_an.dta)
	hh_n <- aggregate(b09 ~ hhid, data = r8, FUN = length)
	names(hh_n) <- c("hhid", "hh_size")
	hh_n$hhid <- as.character(hh_n$hhid)

	r8_h <- r8[!is.na(r8$b12) & trimws(as.character(r8$b12)) == "Household head", ]
	r8_h <- r8_h[!duplicated(r8_h$hhid), ]
	d_hh <- data.frame(
		hhid = as.character(r8_h$hhid),
		adm1 = trimws(as.character(r8_h$prov)),
		adm2 = trimws(as.character(r8_h$dist)),
		sex = tolower(trimws(as.character(r8_h$b11))),
		is_head = TRUE,
		age = as.numeric(r8_h$b14),
		civil_status = tolower(trimws(as.character(r8_h$b13))),
		education = tolower(trimws(as.character(r8_h$b15)))
	)
	d_hh$age[!is.na(d_hh$age) & d_hh$age < 12] <- NA_real_
	d_hh <- merge(d_hh, hh_n, by = "hhid", all = TRUE)

	# Total household farmland (Land ownership.dta)
	fl_df <- data.frame(hhid = as.character(r12$hhid), farmland = area_ha(r12$d01_2, r12$d01_2unit))
	d_fl <- aggregate(farmland ~ hhid, data = fl_df, FUN = sum_na, na.action = na.pass)

	# Bean fields production and harvest (r1) + variety (r4) + fertilizer (r5) + other inputs (r9)
	stex <- carobiner::replace_values(trimws(ifelse(is.na(r1$e92), as.character(r1$oth_e92), as.character(r1$e92))),
		c("Sandy-loam", "Sand", "Clay (clay loam)", "Other, specify"),
		c("sandy loam", "sand", "clay loam", "unknown"),
		must_have = FALSE
	)
	ten <- tolower(trimws(ifelse(is.na(r1$e93), as.character(r1$oth_e93), as.character(r1$e93))))
	ten[ten == ""] <- NA_character_
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		field_id = as.character(r1$e5),
		adm1 = trimws(as.character(r1$prov)),
		adm2 = trimws(as.character(r1$dist)),
		crop = "common bean",
		field_size = area_ha(r1$e81, r1$e81unit),
		land_form = tolower(trimws(as.character(r1$e91))),
		soil_texture = tolower(stex),
		land_tenure = ten,
		irrigated = grepl("Yes", as.character(r1$e106), ignore.case = TRUE),
		variety_code = as.character(r1$variety_n),
		harv_kg = mass_kg(r1$h04, r1$h04_unit),
		yield_isfresh = FALSE,
		planting_date = "2018"
	)

	d2 <- data.frame(
		hhid = as.character(r4$hhid),
		field_id = as.character(r4$field_id),
		variety_code = as.character(r4$variety_id),
		variety = trimws(as.character(r4$variety_name1))
	)
	d2 <- d2[!duplicated(d2[, c("hhid", "field_id", "variety_code")]), ]
	d_bean <- merge(d1, d2, by = c("hhid", "field_id", "variety_code"), all.x = TRUE)

	# Chemical fertilizers on bean fields (r5)
	ft_raw <- trimws(as.character(r5$e16_name))
	ft <- carobiner::replace_values(ft_raw,
		c("Compound D (Basal)", "Compound C", "Compound L", "Compound l", "coumpound L", "Fertilizer L",
		  "Compound S", "Lime", "Urea", "None", "none", "Top dressing",
		  "0", "999", "O", "Pesticide rogor", "Manure", "Cattle manure", "Castle manure", "Cow manure"),
		c("D-compound", "C-compound", "L-compound", "L-compound", "L-compound", "L-compound",
		  "S-compound", "lime", "urea", "none", "none", "unknown",
		  NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_),
		must_have = FALSE
	)
	f_kg <- mass_kg(r5$e17_qty, r5$e17_unit)
	f_cost <- as.numeric(r5$e17_cost)
	f_cost[!is.na(f_cost) & f_cost < 0] <- NA_real_
	r5_df <- data.frame(
		hhid = as.character(r5$hhid),
		field_id = as.character(r5$field_id),
		fertilizer_type = ft,
		fert_kg = f_kg,
		fert_cost = f_cost
	)
	d3_num <- aggregate(cbind(fert_kg, fert_cost) ~ hhid + field_id, data = r5_df, FUN = sum_na, na.action = na.pass)
	d3_typ <- aggregate(fertilizer_type ~ hhid + field_id, data = r5_df, FUN = paste_uniq, na.action = na.pass)
	d3 <- merge(d3_num, d3_typ, by = c("hhid", "field_id"), all = TRUE)
	d_bean <- merge(d_bean, d3, by = c("hhid", "field_id"), all.x = TRUE)

	# Organic inputs and pesticide use flags on bean fields (r9)
	om_cost <- as.numeric(r9$e18_cost)
	om_cost[!is.na(om_cost) & om_cost < 0] <- NA_real_
	d9 <- data.frame(
		hhid = as.character(r9$hhid),
		field_id = as.character(r9$field_id),
		OM_used = grepl("Yes", as.character(r9$e181), ignore.case = TRUE),
		om_kg = mass_kg(r9$e18_qty, r9$e18_unit),
		om_cost = om_cost,
		herbicide_used = (!is.na(r9$e19_qty1) & as.numeric(r9$e19_qty1) > 0) | (!is.na(r9$e19_qty2) & as.numeric(r9$e19_qty2) > 0),
		fungicide_used = !is.na(r9$e20_qty) & as.numeric(r9$e20_qty) > 0,
		insecticide_used = !is.na(r9$e20_2_qty) & as.numeric(r9$e20_2_qty) > 0,
		biocide_used = !is.na(r9$e20_3_qty) & as.numeric(r9$e20_3_qty) > 0
	)
	d9 <- d9[!duplicated(d9[, c("hhid", "field_id")]), ]
	d_bean <- merge(d_bean, d9, by = c("hhid", "field_id"), all.x = TRUE)

	ok_b <- !is.na(d_bean$field_size) & d_bean$field_size > 0
	d_bean$yield <- ifelse(ok_b & !is.na(d_bean$harv_kg), d_bean$harv_kg / d_bean$field_size, NA_real_)
	d_bean$fertilizer_amount <- ifelse(ok_b & !is.na(d_bean$fert_kg), d_bean$fert_kg / d_bean$field_size, NA_real_)
	d_bean$fertilizer_price <- ifelse(!is.na(d_bean$fert_cost) & !is.na(d_bean$fert_kg) & d_bean$fert_kg > 0, d_bean$fert_cost / d_bean$fert_kg, NA_real_)
	d_bean$OM_amount <- ifelse(ok_b & !is.na(d_bean$om_kg), d_bean$om_kg / d_bean$field_size, NA_real_)
	d_bean$OM_price <- ifelse(!is.na(d_bean$om_cost) & !is.na(d_bean$om_kg) & d_bean$om_kg > 0, d_bean$om_cost / d_bean$om_kg, NA_real_)
	d_bean$harv_kg <- d_bean$fert_kg <- d_bean$fert_cost <- d_bean$om_kg <- d_bean$om_cost <- NULL

	# All crops grown (r7)
	crp7 <- tolower(trimws(as.character(r7$crop_name)))
	crp7 <- carobiner::replace_values(crp7,
		c("bambara nuts", "beans", "buternut", "butternuts", "butternuts and covo",
		  "carrots", "chilli", "chilly", "tabasco chilli", "covo", "covo leaf veg", "leaf vegetables covo",
		  "groundnuts", "leaf veg", "leaf vegetables", "leafy vegetabbles", "leafy vegetable", "leafy vegetables",
		  "melons", "onions", "king onions", "paprika", "peas", "potatoes", "irish potatoes",
		  "rape", "rape and covo", "soya bean", "sweet cabbage", "cabbages", "sweet potatoes",
		  "tomatoe", "tomatoes", "vegetables", "water melon", "water melons",
		  "butternuts, carrots", "peas, carrots", "winter squash, carrot", "pea, carrot"),
		c("bambara groundnut", "common bean", "winter squash", "winter squash", "winter squash",
		  "carrot", "chili pepper", "chili pepper", "chili pepper", "vegetable", "vegetable", "vegetable",
		  "groundnut", "vegetable", "vegetable", "vegetable", "vegetable", "vegetable",
		  "melon", "onion", "onion", "bell pepper", "pea", "potato", "potato",
		  "rapeseed", "rapeseed", "soybean", "cabbage", "cabbage", "sweetpotato",
		  "tomato", "tomato", "vegetable", "watermelon", "watermelon",
		  "winter squash; carrot", "pea; carrot", "winter squash; carrot", "pea; carrot"),
		must_have = FALSE
	)
	crp7[crp7 == ""] <- NA_character_
	a7 <- area_ha(r7$d_area, r7$d_areaunit)
	h7 <- mass_kg(r7$d_qty, r7$d_unit)
	s7 <- mass_kg(r7$d_qtysold, r7$d_unit)
	inc7 <- as.numeric(r7$d_inc)
	inc7[!is.na(inc7) & inc7 <= 0] <- NA_real_

	d_crop <- data.frame(
		hhid = as.character(r7$hhid),
		adm1 = trimws(as.character(r7$prov)),
		adm2 = trimws(as.character(r7$dist)),
		planting_date = ifelse(grepl("2017", as.character(r7$season_name)), "2017", "2018"),
		crop = crp7,
		field_size = a7,
		yield = ifelse(!is.na(a7) & a7 > 0 & !is.na(h7), h7 / a7, NA_real_),
		crop_amount_sold = s7,
		yield_marketable = ifelse(!is.na(a7) & a7 > 0 & !is.na(s7), s7 / a7, NA_real_),
		crop_price = ifelse(!is.na(inc7) & !is.na(s7) & s7 > 0, inc7 / s7, NA_real_),
		yield_isfresh = TRUE
	)
	d_crop <- d_crop[!is.na(d_crop$crop), ]
	# Keep non-bean crops from Crops grown.dta (plus 2017 bean season) to avoid duplicating 2018 bean fields
	d_crop <- d_crop[!(d_crop$crop == "common bean" & d_crop$planting_date == "2018" & d_crop$hhid %in% d_bean$hhid), ]

	# Stack bean-field records and other-crop records cleanly, then merge household metadata
	d <- carobiner::bindr(d_bean, d_crop)
	d <- merge(d, d_hh[, c("hhid", "sex", "is_head", "age", "civil_status", "education", "hh_size")], by = "hhid", all.x = TRUE)
	d <- merge(d, d_fl, by = "hhid", all.x = TRUE)

	# District centroids (geo_from_source = FALSE)
	geo <- data.frame(
		adm2 = c("Nyanga", "Mberengwa", "Chipinge", "Chimanimani", "Guruve", "Centenary", "Marondera",
			"Uzumba Maramba Pfungwe", "Mwenezi", "Lupane", "Binga", "Insiza", "Gokwe South", "Kwekwe",
			"Chirumhanzu", "Shurugwi"),
		longitude = c(32.7403, 29.9180, 32.6195, 32.8730, 30.7033, 31.1163, 31.5461,
			31.9100, 30.7270, 27.7591, 27.3390, 29.1890, 28.9220, 29.8220, 29.8300, 29.9761),
		latitude = c(-18.2180, -20.4780, -20.1936, -19.8033, -16.6608, -16.7290, -18.1879,
			-17.2270, -21.4190, -18.9300, -17.6220, -19.7810, -18.2040, -18.9240, -18.9180, -19.6767)
	)
	d <- merge(d, geo, by = "adm2", all.x = TRUE)

	# Assign yield_part by crop
	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "pearl millet", "finger millet", "millet", "wheat", "rice")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "groundnut", "bambara groundnut", "cowpea", "soybean", "pea", "sunflower", "rapeseed", "sesame", "cotton")] <- "seed"
	d$yield_part[d$crop %in% c("sweetpotato", "cassava", "carrot")] <- "roots"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop == "onion"] <- "bulbs"
	d$yield_part[d$crop %in% c("tomato", "winter squash", "pumpkin", "watermelon", "melon", "chili pepper", "bell pepper", "okra", "banana", "cucumber")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "vegetable", "tobacco", "kale")] <- "leaves"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$country <- "Zimbabwe"
	d$currency <- "USD"
	d$survey_year <- 2018L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$trial_id <- ifelse(!is.na(d$field_id), paste(d$hhid, d$field_id, sep = "_"), paste(d$hhid, d$planting_date, d$crop, sep = "_"))
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
