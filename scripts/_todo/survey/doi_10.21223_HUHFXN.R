# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# expected_yield: yield expected by the farmer, for fields that were not yet harvested (kg/ha).
# expected_harvest_date: planned date of harvest, for fields that were not yet harvested.
# row_spacing_class: distance between rows (cm).
# plant_spacing_class: distance between plants in the row (cm).
# farmland_owned_class: size of the land owned (ha).
# crop_use: share of the potatoes harvested in the past 12 months that is sold.

## NEW VALUES
# insecticide_product: profenofos
# OM_type: goat manure, pig manure, sheep manure
# land_prep_method: flat

carob_script <- function(path) {

"Dataset for: Rapid appraisal of potato production practices in Rwanda

Assessment of the current status of agronomy practices in potato cultivation in Rwanda through a farm survey with 288 households. Five districts in Rwanda were selected for the study based on the total area under potato cultivation: Nyabihu, Rubavu, Musanze, Burera and Gicumbi. Most of the sectors in those districts are located in two major agroecological zones: the Cone and High Volcanic Plains and the Buberuka Highlands."

	issues <- "
	Harvests are reported by the farmer. The field area was measured by the survey team.
	There are 225 fields that were not yet harvested. For these there is only an expected yield.
	The amounts of organic matter are not reported.
	The farmers did not know the composition of the NPK fertilizer in 33 fields.
	Spray products are local names. 'Tioda', 'Dudu' and others were not identified.
	"

	notes <- "
	Each record is the main potato field of a household in season 2020A.
	Two of the 289 records are copies (Musanze_029 and Musanze_037). One was removed. The abstract has 288 households.
	Yield is the harvest (kg) divided by the field area. Expected yields above 100 t/ha were set to NA.
	N, P and K are the amounts per field in the three fertilizer tables, divided by the area.
	N, P, K and the fertilizer amount are NA if a fertilizer of unknown composition was used, including liquid fertilizers ('Magi magi').
	Fertilizer amounts above 1000 kg/ha were set to NA. Most are from very small fields.
	Dithane is mancozeb, Ridomil is metalaxyl and mancozeb, Roket is profenofos and cypermethrin.
	The number of fungicide applications is that of the product used most often, because products may be mixed.
	Pests and diseases are the ones that the farmer saw in the field.
	The field coordinates are GPS measurements.
	A planting date after the interview, and planned harvest dates more than 200 days after planting were set to NA.
	NOT PROCESSED
	Who does the work, assets, other crops grown and eaten, livestock, food shortage months, training and protective clothing.
	The main problems with growing potato, and the buyers of the harvest.
	Potato crops of the three previous seasons, except for the last crop.
	"

	uri <- "doi:10.21223/HUHFXN"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "Survey of 288 households in 12 sectors of five districts, November and December 2019",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;fertilizer_amount",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85,
		carob_effort = 8
	)

	f1 <- ff[basename(ff) == "001_Rwanda_Potato_Production_Rapid.xlsx"]
	f3 <- ff[basename(ff) == "003_fertilizers_of_Rwanda_q010_group_q011_group_part_3_s4.xlsx"]
	f4 <- ff[basename(ff) == "004_fertilizer_of_Rwanda_q010_group_q011_group_part_3_s5.xlsx"]
	f5 <- ff[basename(ff) == "005_fertilizer_of_Rwanda_q010_group_q011_group_part_3_s6.xlsx"]
	f6 <- ff[basename(ff) == "006_fertilizer_of_Rwanda_q010_group_q011_group_part_3_s8.xlsx"]

	r1 <- carobiner::read.excel(f1, na=c("", "NA"), guess_max=300)
	r3 <- carobiner::read.excel(f3)
	r4 <- carobiner::read.excel(f4)
	r5 <- carobiner::read.excel(f5)
	r6 <- carobiner::read.excel(f6)

	# keep the question number, without the names of the sections of the form
	names(r1) <- make.unique(basename(names(r1)))
	names(r3) <- basename(names(r3))
	names(r4) <- basename(names(r4))
	names(r5) <- basename(names(r5))
	names(r6) <- basename(names(r6))

	r1 <- r1[r1$code != "Musanze_037", ]
	area <- r1$q060 / 10000

	# answers with several options are separated by a space
	pick <- function(x, from, to) {
		m <- sapply(1:length(from), \(i) ifelse(grepl(from[i], x, fixed=TRUE), to[i], NA))
		m <- apply(m, 1, \(i) paste(unique(stats::na.omit(i)), collapse=";"))
		ifelse(m == "", NA, m)
	}

	varieties <- c("Rutuku", "Kinigi", "Rwangume", "Peko", "Kirundo", "Rwashaki", "Kuruseke", "Cruza", "Gikungu")
	crops1 <- c("Maize", "Peas", "Climbing bean", "Potato", "Wheat", "Sorghum", "Pyrethrum")
	crops2 <- c("maize", "pea", "common bean", "potato", "wheat", "sorghum", "pyrethrum")

	variety <- pick(r1$q071, varieties, varieties)
	i <- grepl("Other", r1$q071)
	variety[i] <- ifelse(is.na(variety[i]), r1$q071_oth[i], paste(variety[i], r1$q071_oth[i], sep=";"))

	# spacing was asked in a different question for each type of land preparation
	rows <- ifelse(!is.na(r1$q084d), r1$q084d, ifelse(!is.na(r1$q0843), r1$q0843, ifelse(!is.na(r1$q084c), r1$q084c, r1$q084c2)))
	plants <- ifelse(!is.na(r1$q085d), r1$q085d, ifelse(!is.na(r1$q085), r1$q085, ifelse(!is.na(r1$q085ddd), r1$q085ddd, r1$q085ddd2)))

	fdates <- cbind(as.character(as.Date(r1$q102b)), as.character(as.Date(r1$q108)), as.character(as.Date(r1$q108b)))

	d <- data.frame(
		index = r1$`_index`,
		hhid = r1$code,
		country = "Rwanda",
		adm2 = r1$q004,
		adm3 = r1$q005,
		adm4 = r1$q007,
		location = r1$q008,
		latitude = r1$`_gps_points_latitude`,
		longitude = r1$`_gps_points_longitude`,
		elevation = r1$`_gps_points_altitude`,
		geo_from_source = TRUE,
		geo_source = "GPS",
		geo_uncertainty = r1$`_gps_points_precision`,
		date = as.character(as.Date(r1$q003)),
		crop = "potato",
		on_farm = TRUE,
		is_survey = TRUE,
		sex = tolower(r1$q016),
		is_head = r1$q017 == "Yes",
		civil_status = tolower(r1$q019),
		age_group = r1$q020,
		education_years = r1$q021,
		hh_size = r1$q023 + r1$q024 + r1$q025,
		farmland_owned_class = gsub(" ha.*", "", r1$q026),
		cooperative_member = r1$q044 == "Yes",
		crop_use = r1$q055,
		field_size = area,
		land_tenure = c(Own="owned", Rent="rented")[r1$q060c],
		landscape_position = tolower(r1$q061),
		soil_type = ifelse(r1$q062 == "Other", r1$q062_oth, r1$q062),
		variety = variety,
		intercropped = r1$q072 == "Yes",
		intercrops = pick(r1$q073, crops1, crops2),
		previous_crop = pick(r1$q074, crops1, crops2),
		planting_date = as.character(as.Date(r1$q080)),
		harvest_date = as.character(as.Date(r1$q118)),
		expected_harvest_date = as.character(as.Date(r1$q118b)),
		seed_source = pick(r1$q081, c("From own farm", "Non-certified seeds purchased at market", "From neighbour", "Certified seeds purchased from registered multiplier", "Certified seeds purchased from RAB"), c("own farm", "market (not certified)", "neighbour", "seed multiplier (certified)", "RAB (certified)")),
		land_prep_method = c("Flat"="flat", "Wide ridges"="ridge tillage", "Raised beds separated by furrows"="raised beds", "Narrow ridges (with one line of plants per ridge)"="ridge tillage")[r1$q083],
		row_spacing_class = gsub(" cm", "", rows),
		plant_spacing_class = gsub("20- 40", "20 - 40", gsub(" cm", "", plants)),
		weeding_times = as.integer(r1$q088),
		herbicide_used = r1$q089 == "Yes",
		OM_used = r1$q094 == "Yes",
		OM_type = pick(r1$q095, c("Cattle manure", "Sheep manure", "Chicken manure", "Compost", "Goat manure", "Pig manure"), c("cattle dung", "sheep manure", "poultry manure", "compost", "goat manure", "pig manure")),
		fertilizer_used = r1$q100 == "Yes",
		fertilizer_date = apply(fdates, 1, \(i) paste(stats::na.omit(i), collapse=";")),
		yield = r1$q119b / area,
		expected_yield = r1$q119 / area,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		yield_moisture = as.numeric(NA),
		disease = pick(r1$q115, c("Late blight", "Bacterial wilt", "Potato viruses"), c("potato late blight", "bacterial wilt", "virus")),
		pest_species = pick(r1$q116, c("Leaf miner", "Potato tuber moth", "Aphids", "Nematodes"), c("leafminer", "potato tuber moth", "aphid", "nematode")),
		irrigated = NA
	)
	d$hh_size[d$hh_size == 0] <- NA
	d$fertilizer_date[d$fertilizer_date == ""] <- NA
	d$adm1 <- ifelse(d$adm2 %in% c("Rubavu", "Nyabihu"), "Iburengerazuba", "Amajyaruguru")
	d$expected_yield[which(d$expected_yield > 100000)] <- NA
	d$planting_date[d$planting_date > d$date] <- NA
	i <- which(as.Date(d$expected_harvest_date) - as.Date(d$planting_date) > 200)
	d$expected_harvest_date[i] <- NA

	# one application (r3), and the first (r4) and second (r5) of two applications
	fert <- data.frame(
		index = c(r3$`_parent_index`, r4$`_parent_index`, r5$`_parent_index`),
		product = c(r3$cur_selection_lbl2, r4$cur_selection_lbl6, r5$cur_selection_lbl7),
		amount = c(r3$q103, r4$q103d, r5$q103b)
	)
	# P2O5 to P and K2O to K
	content <- data.frame(
		product = c("NPK 17:17:17", "DAP", "Urea", "NPK 15:9:20 + S, B, Zn, Mg, Mn", "NPK (unknown composition)", "Other (1)"),
		fertilizer_type = c("NPK", "DAP", "urea", "NPK", "NPK", "unknown"),
		N = c(17, 18, 46, 15, NA, NA) / 100,
		P = c(17, 46, 0, 9, NA, NA) / 100 / 2.29,
		K = c(17, 0, 0, 20, NA, NA) / 100 / 1.2051
	)
	fert <- merge(fert, content, by="product", all.x=TRUE)
	fert$fertilizer_amount <- ifelse(fert$product == "Other (1)", NA, fert$amount)
	fert$N_fertilizer <- fert$N * fert$amount
	fert$P_fertilizer <- fert$P * fert$amount
	fert$K_fertilizer <- fert$K * fert$amount
	v <- c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")
	total <- aggregate(fert[, v], fert["index"], sum)
	types <- aggregate(fert["fertilizer_type"], fert["index"], \(i) paste(sort(unique(i)), collapse=";"))
	d <- merge(d, total, by="index", all.x=TRUE)
	d <- merge(d, types, by="index", all.x=TRUE)
	d[, v] <- d[, v] / d$field_size
	d[which(d$fertilizer_amount > 1000), v] <- NA
	d[!d$fertilizer_used, v] <- 0
	d$fertilizer_type[!d$fertilizer_used] <- "none"

	spray <- data.frame(
		index = r6$`_parent_index`,
		product = r6$cur_selection_lbl9,
		times = as.integer(r6$q113)
	)
	fungicides <- spray[spray$product %in% c("Dithane", "Ridomil"), ]
	fungicides <- aggregate(cbind(fungicide_times=times, ridomil=product == "Ridomil") ~ index, fungicides, max)
	fungicides$fungicide_product <- ifelse(fungicides$ridomil == 1, "mancozeb;metalaxyl", "mancozeb")
	insecticides <- spray[!(spray$product %in% c("Dithane", "Ridomil", "Mbolea yamajimaji", "Magi magi", "Other", NA)), ]
	insecticides$insecticide_product <- c(Roket="profenofos;cypermethrin", Imidacroplid="imidacloprid", Tioda="unknown", Dudu="unknown")[insecticides$product]
	products <- aggregate(insecticides["insecticide_product"], insecticides["index"], \(i) paste(unique(i), collapse=";"))
	times <- aggregate(list(insecticide_times=insecticides$times), insecticides["index"], max)
	d <- merge(d, fungicides[, c("index", "fungicide_times", "fungicide_product")], by="index", all.x=TRUE)
	d <- merge(d, products, by="index", all.x=TRUE)
	d <- merge(d, times, by="index", all.x=TRUE)
	d$fungicide_used <- !is.na(d$fungicide_product)
	d$insecticide_used <- !is.na(d$insecticide_product)
	d$index <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
