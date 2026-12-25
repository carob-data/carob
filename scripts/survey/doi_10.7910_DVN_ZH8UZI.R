# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Rapid Characterisation of Farming Systems in Africa RISING- Ghana

Baseline household and community survey conducted under the Africa RISING project in northern Ghana (Northern Region, Upper West and Upper East) in 2013, covering the 2012 cropping season. Data includes crop production across multiple plots per household, land use, livestock, labor and household demographics.
"

issues <- "
	The grade of NPK is only given for four fields; 15-15-15 was used for the others.
	Bags were taken to be 50 kg, as in the questionnaire; 'cocoa' and 'maxi' bags may be heavier.
	Numbers without a unit in the fertilizer text (e.g. 'NPK1 SA1') were taken to be bags.
	It is not known if groundnut was weighed with or without shells.
	Districts and communities are in the questionnaire, but not in the data.
"

notes <- "
	The Upper East and Upper West households were added; there are no crop data for these regions.
	Subplot area is used if available. For plots with one crop the area of the plot is used.
	Harvest without a unit is only used if the same amount is in bags or kg in the production table.
	'Ammonia' and 'SA' are sulphate of ammonia (21% N, 24% S).
	N, P, K and S are NA if the amount is not known for all products that supply the nutrient.
	Yams and cassava harvested in number of tubers have no yield.
	Yield is NA if below 100 kg/ha, and for all yam (tubers, or a few bags).
	Pepper is chili pepper (it was black pepper before); 'G pepper' (sweet) is bell pepper.
	Ages below 15 were set to NA; household size is NA if below half the number of listed members.
	NOT PROCESSED: two households (7 fields) that only have crops in the land use and production tables.
	NOT PROCESSED: harvest in tubers or without a unit, sales and prices (unit unclear), labour, residues.
	NOT PROCESSED: assets, housing, income ranking, milk production, food shortage, dogs.
"

	uri <- "doi:10.7910/DVN/ZH8UZI"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "WUR",
		publication = NA,
		project = "Africa RISING",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Stella Muthoni",
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2026-06-09",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "NorthernRegion.csv"]
	f2 <- ff[basename(ff) == "UpperEast.csv"]
	f3 <- ff[basename(ff) == "UpperWest.csv"]

	r1 <- read.csv(f1, na.strings=c("", " ", "NA"), strip.white=TRUE)
	r2 <- read.csv(f2, na.strings=c("", " ", "NA"), strip.white=TRUE)
	r3 <- read.csv(f3, na.strings=c("", " ", "NA"), strip.white=TRUE)

	# the numbers of the questionnaires are not unique, not even by interviewer
	r1$hhid <- paste0("N", 1:nrow(r1))
	r2$hhid <- paste0("UE", 1:nrow(r2))
	r3$hhid <- paste0("UW", 1:nrow(r3))
	r1$adm1 <- "Northern"
	r2$adm1 <- "Upper East"
	r3$adm1 <- "Upper West"

	# Upper East has codes that follow the order of the options in the questionnaire
	r2$A2 <- c("Male", "Female")[r2$A2]
	r2$A3 <- c("Yes", "No")[r2$A3]
	r2$HIGH_SCHO <- c("Primary", "JHS", "SHS", "Post SHS", "University", "Informal/Other", "None")[r2$HIGH_SCHO]

	r <- carobiner::bindr(r1, r2, r3)

	total <- function(x) {
		out <- rowSums(x, na.rm=TRUE)
		out[rowSums(!is.na(x)) == 0] <- NA
		out
	}

	# households
	d1 <- data.frame(
		hhid = r$hhid,
		country = "Ghana",
		adm1 = r$adm1,
		is_survey = TRUE,
		on_farm = TRUE,
		interview_date = ifelse(is.na(r$DAY), "2013-09", paste0("2013-09-0", r$DAY)),
		farmer_gender = tolower(r$A2),
		age = ifelse(r$A2A < 15, NA, r$A2A),
		is_head = r$A3 == "Yes",
		# education of the household head, not of the respondent
		education = gsub("shs", "senior high school", gsub("jhs", "junior high school", tolower(r$HIGH_SCHO))),
		hh_size = r$TOT_NOHH,
		hh_adult_men = total(r[, paste0("NO_ADU_MAL.", 1:3)]),
		hh_adult_women = total(r[, paste0("NO_FEM.", 1:3)]),
		hh_child_18 = r$TOTAL_CHILD.1
	)
	members <- total(d1[, c("hh_adult_men", "hh_adult_women", "hh_child_18")])
	d1$hh_size[which(d1$hh_size < (members / 2))] <- NA

	# center of the regions
	geo <- data.frame(
		adm1 = c("Northern", "Upper East", "Upper West"),
		longitude = c(-1, -0.687, -2.0921),
		latitude = c(9.5, 10.807, 10.367),
		geo_uncertainty = c(150000, 90000, 110000),
		geo_source = c("unknown", rep("Overture Maps divisions 2026-12-16", 2)),
		geo_from_source = FALSE
	)
	d1 <- merge(d1, geo, by="adm1", all.x=TRUE)

	# crops, up to six fields per household
	# the production table has five products
	r1$PRODUCU.6 <- r1$PRODUCTION_QTY.6 <- r1$UNIT_FOR_PRODTION.6 <- NA
	d2 <- lapply(1:6, function(i) {
		x <- r1[, grep(paste0("\\.", i, "$"), names(r1))]
		names(x) <- gsub("\\.[1-6]$", "", names(x))
		data.frame(
			hhid = r1$hhid,
			field_id = as.character(i),
			crop = tolower(x$MAIN_CROP),
			landuse_crop = tolower(x$MAJOR_CROP),
			plot_area = x$PHYSICAL_AREA,
			subplot = x$SUB_PLOT,
			subplot_area = x$SIZE_OF_SUB_PLOT,
			intercrops = tolower(x$MAJOR_INTERCROP),
			variety = tolower(x$INDICATE_VARIETY),
			seed_source = tolower(x$SOURCE_OF_SEED),
			fert_yesno = x$MINERAL_FERTILIZER,
			fert = gsub(" ", "", toupper(x$QUANTITY_AND_TYPE)),
			OM_used = x$ORGANIC_INPUTS == "Yes",
			harvest = gsub(" ", "", toupper(x$TOTAL_HARVEST)),
			production_crop = tolower(x$PRODUCU),
			production = x$PRODUCTION_QTY,
			production_unit = toupper(x$UNIT_FOR_PRODTION)
		)
	})
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$crop), ]

	# areas are in acres. If there is no subplot, use the size of the plot with that crop
	i <- is.na(d2$subplot_area) & is.na(d2$subplot) & (d2$crop == d2$landuse_crop)
	d2$subplot_area[which(i)] <- d2$plot_area[which(i)]
	d2$field_size <- d2$subplot_area * 0.4046863

	# harvest in kg
	number <- function(x) as.numeric(replace(x, x == "", NA))
	amount <- number(gsub("[^0-9].*", "", d2$harvest))
	bagkg <- rep(50, nrow(d2))
	same <- (d2$crop == d2$production_crop) & (amount == d2$production)
	i <- which(same & grepl("KG/BAG", d2$production_unit))
	bagkg[i] <- as.numeric(gsub("KG/BAG", "", d2$production_unit[i]))
	d2$kg <- NA
	i <- grepl("KG$", d2$harvest)
	d2$kg[i] <- amount[i]
	i <- grepl("BAG", d2$harvest)
	d2$kg[i] <- amount[i] * bagkg[i]
	i <- which(grepl("^[0-9]+$", d2$harvest) & same & grepl("^BAG", d2$production_unit))
	d2$kg[i] <- amount[i] * bagkg[i]

	clean <- function(x, from) {
		i <- match(x, names(from))
		x[!is.na(i)] <- from[i[!is.na(i)]]
		x
	}
	crops <- c("b beans"="bambara groundnut", "casava"="cassava", "g nut"="groundnut", "g nuts"="groundnut", "g pepper"="bell pepper",
		"maize 30%"="maize", "okro"="okra", "own"=NA, "pepper"="chili pepper", "soyabean"="soybean", "watermel"="watermelon")
	d2$crop <- clean(d2$crop, crops)
	# "own" is a seed source that was entered in the wrong column
	d2$intercrops <- clean(d2$intercrops, crops)

	d2$variety_type <- ifelse(d2$variety %in% c("local", "improved"), d2$variety, NA)
	varieties <- c("0batampa"="obatanpa", "obaatapa"="obatanpa", "obataapa"="obatanpa", "obatampa"="obatanpa", "okomasa"="akomasa",
		"afefe"="afife", "afifi"="afife", "tops"="topsii", "topsi"="topsii", "chekopa"="chekopag", "chocopag"="chekopag",
		"larbako"="laribako", "labako"="laribako", "gbeno"="gbena", "janguma"="jenguma", "kpuna"="puna", "confem"="konfem", "konfirm"="konfem",
		# not the name of a variety
		"local"=NA, "improved"=NA, "maize"=NA, "white"=NA, "yellow m"=NA, "short"=NA, "sweet"=NA, "sari"=NA)
	d2$variety <- clean(d2$variety, varieties)
	d2$seed_source <- clean(d2$seed_source, c("0wn"="own", "owned"="own", "maeket"="market", "mofa"="MoFA", "mida"="MiDA", "sari"="SARI",
		"masara"="Masara", "comm."="community", "input"="input dealer"))

	# fertilizer products (kg). SA is ammonium sulfate, 0 is not used, NA is not known
	bag <- 50
	fert <- as.data.frame(rbind(
		c("AMMONIA", 0, NA, 0),
		c("AMMONIA/NPK", NA, NA, 0),
		c("NPK/AMMONIA", NA, NA, 0),
		c("NPKAMMONIA", NA, NA, 0),
		c("NPK", NA, 0, 0),
		c("NPK151515", NA, 0, 0),
		c("NPK3310", NA, 0, 0),
		c("NPKSA", NA, NA, 0),
		c("NPKUREA", NA, 0, NA),
		c("SA", 0, NA, 0),
		c("UREA", 0, 0, NA),
		# probably one of these is NPK
		c("SA1SA1", NA, NA, 0),
		c("NPK100KG", 100, 0, 0),
		c("NPK1OOKG", 100, 0, 0),
		c("NPK150KG", 150, 0, 0),
		c("NPK200KG", 200, 0, 0),
		c("NPK300KG", 300, 0, 0),
		c("NPK1200KG", 1200, 0, 0),
		c("NPK50KGAMMONIA", 50, NA, 0),
		c("NPK25KGSA20KG", 25, 20, 0),
		c("NPK50KGSA50KG", 50, 50, 0),
		c("NPK100KGSA100KG", 100, 100, 0),
		c("NPK150KGSA100KG", 150, 100, 0),
		c("NPK150KGSA150KG", 150, 150, 0),
		c("SA100KG", 0, 100, 0),
		c("NPK1BAG", 1*bag, 0, 0),
		c("NPK2BAGS", 2*bag, 0, 0),
		c("NPK6BAGS", 6*bag, 0, 0),
		c("NPK1515151BAG", 1*bag, 0, 0),
		c("NPK2310053BAGS", 3*bag, 0, 0),
		c("NPK1SA1", 1*bag, 1*bag, 0),
		c("SA1NPK1", 1*bag, 1*bag, 0),
		c("NPK2SA2", 2*bag, 2*bag, 0),
		c("NPK3SA3", 3*bag, 3*bag, 0),
		c("NPK1BAGSA1BAG", 1*bag, 1*bag, 0),
		c("NPK2BAGSSA2BAGS", 2*bag, 2*bag, 0),
		c("NPK3BAGSSA2BAGS", 3*bag, 2*bag, 0),
		c("NPK7BAGSSA6BAGS", 7*bag, 6*bag, 0),
		c("NPK8BAGSSA4BAGS", 8*bag, 4*bag, 0),
		c("NPK10BAGSSA7BAG", 10*bag, 7*bag, 0),
		c("SA2", 0, 2*bag, 0),
		c("SA2BAGS", 0, 2*bag, 0)
	))
	names(fert) <- c("fert", "NPK", "SA", "urea")
	fert$NPK <- as.numeric(fert$NPK)
	fert$SA <- as.numeric(fert$SA)
	fert$urea <- as.numeric(fert$urea)
	type <- cbind(ifelse(fert$NPK %in% 0, "", "NPK"), ifelse(fert$SA %in% 0, "", "DAS"), ifelse(fert$urea %in% 0, "", "urea"))
	fert$fertilizer_type <- gsub("^;+|;+$", "", gsub(";+", ";", apply(type, 1, paste, collapse=";")))

	i <- match(d2$fert, fert$fert)
	npk <- fert$NPK[i]
	sa <- fert$SA[i]
	urea <- fert$urea[i]
	d2$fertilizer_type <- fert$fertilizer_type[i]
	# "Yara" and "Yaro" are a brand. The product is not known
	d2$fertilizer_type[grepl("^YAR", d2$fert)] <- "unknown"

	d2$fertilizer_used <- ifelse(is.na(d2$fert), d2$fert_yesno == "Yes", TRUE)
	none <- which(!d2$fertilizer_used)
	npk[none] <- sa[none] <- urea[none] <- 0
	d2$fertilizer_type[none] <- "none"

	# 15-15-15 unless it is 23-10-5
	i <- d2$fert %in% "NPK2310053BAGS"
	d2$N_fertilizer <- (npk * ifelse(i, 0.23, 0.15) + sa * 0.21 + urea * 0.46) / d2$field_size
	d2$P_fertilizer <- npk * ifelse(i, 0.10, 0.15) / 2.29 / d2$field_size
	d2$K_fertilizer <- npk * ifelse(i, 0.05, 0.15) / 1.2051 / d2$field_size
	d2$S_fertilizer <- sa * 0.24 / d2$field_size

	d2$yield <- d2$kg / d2$field_size
	d2$yield[which(d2$yield < 100)] <- NA
	d2$yield[d2$crop == "yam"] <- NA
	d2$yield_part <- c("bambara groundnut"="seed", "bell pepper"="fruit", cassava="roots", "chili pepper"="fruit", cotton="bolls",
		cowpea="seed", groundnut="pod", maize="grain", okra="fruit", rice="grain", soybean="seed", watermelon="fruit", yam="tubers")[d2$crop]
	d2$yield_isfresh <- TRUE

	# the 2012 cropping season
	d2$planting_date <- "2012"

	d2 <- d2[, c("hhid", "field_id", "field_size", "crop", "intercrops", "variety", "variety_type", "seed_source", "planting_date",
		"fertilizer_used", "fertilizer_type", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "OM_used",
		"yield", "yield_part", "yield_isfresh")]
	d <- merge(d1, d2, by="hhid", all.x=TRUE)

	# livestock
	ruminants <- lapply(1:3, function(i) {
		data.frame(
			hhid = r$hhid,
			animal = r[[paste0("C1_SPECIES.", i)]],
			heads = total(r[, paste0(c("NO_YOUNG.", "NO_ADULT."), i)])
		)
	})
	pigs <- data.frame(
		hhid = rep(r$hhid, 2),
		animal = c(r$C2_1_LIVESTOCL.1, r$C2_1LIVESTOCL.2),
		heads = c(r$TOT_NO_ANIM.1, r$TOT_NO_ANIM.2)
	)
	poultry <- data.frame(
		hhid = rep(r$hhid, 4),
		animal = c(r$C3_SPECIET.1, r$C3_SPECIET.2, r$C3_SPECIET.3, r$SPECIET.4),
		heads = c(r$TOTAL_NUMBER_ANIMAL.1, r$TOTAL_NUMBER_ANIMAL.2, r$TOTAL_NUMBER_ANIMAL.3, r$TOTAL_NUMBER_ANIMAL.4)
	)
	dlong <- rbind(do.call(rbind, ruminants), pigs, poultry)
	dlong$animal <- clean(gsub("s$|7$", "", tolower(dlong$animal)), c(cow="cattle", gaot="goat", "fowl"="chicken", "l fowl"="chicken",
		"local"="chicken", "local fowl"="chicken", "localfowl"="chicken", "g fowl"="guinea fowl", "/"=NA, dog=NA))
	dlong <- dlong[!is.na(dlong$animal) & !is.na(dlong$heads) & (dlong$heads > 0), ]
	dlong <- stats::aggregate(heads ~ hhid + animal, dlong, sum)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
