# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# season: "meher" (main rainy season) and "belg" (short rainy season) in Ethiopia

## NEW VARIABLES
# survey_group: "participant" or "control" (household that does not participate in the project)

carob_script <- function(path) {

"
Dataset for: Alleviation of Food Insecurity and Malnutrition in Tigray, Ethiopia, through Promotion of Potato and Sweetpotato: Baseline Nutrition Project

The baseline survey for the project Alleviation of Food Insecurity and Malnutrition in Tigray, Ethiopia, through Promotion of Potato and Sweetpotato, Nutrition Project was conducted from 28th April to 12th 2011. The data was collected from 150 households (HH) (100 participant and 50 non-participant households) in ten rural Kebeles of five districts. HH-level information was collected with regard to socio-economic, agronomic and nutritional indicators focusing on HH asset holding, type of crops grown, yields per hectare, sources of income, contribution of different crops to HH income, food supply and utilization. Descriptive statistics (mean, medium, percentage, standard deviation, T-test and chi-square test) and graphs were used to analyze the data.
The key findings of the baseline survey are. In terms of socio-economic indicators participant and non-participant HH were similar, however, the analysis showed that non-participants HH faced more frequent food shortages during the last 12 months; in particular during the months of July, August and September. In addition, a larger proportion of the non-participant HH belonged to the low to intermediate wealth group. This suggests that non-participants are a more vulnerable group in terms of food security and this will need to be considered in the analysis of the final impact survey data. Potato was grown by around 23% of HH whereas sweet-potato is basically a new crop in the area, grown by less than 7% of HH. Area coverage of potato as compared to other crops was relatively low.  Potato and sweetpotato yields obtained by participants and non-participants were similar. On average a HH produced 17.4 quintal of potato per year, of which approximately 93% was sold. The remaining produce was used for seed and home consumption purposes which indicate that potato is mainly considered as a cash crop.  With regard to the frequency of food consumption, no significant difference between participants and  non-participants  was  found  with  regard  to  cereals,  tubers,  fruit, meat/fish and milk. However, the average milk consumption was significantly higher among children of non-participant HH. The food consumption frequency data was used to calculate a Food Consumption Score (FCS), grouping children aged 6 to 59 months and lactating mother into three categories of food consumption (poor, borderline and acceptable). While 67% of the children in non-participant HH had an acceptable food consumption, this was the case only for 18% of the children of participant HH. This indicates that children from non- participant HH were better fed than children of participant HH. In contrast, breast feeding mothers in the participant group scored better than mothers in the non- participant group. A Dietary Diversity Index (DDI) was calculated to assess diet quality of children aged 6 to 23 months of age and the entire HH. No significant differences between participant and non-participant HH were found for both children and entire HH. However, the findings suggest a significant difference between both groups about the percentage of HH that achieved the minimum DDI (i.e. 81% participant and 72% non- participant HH).
"

issues <- "
	Production in donkey loads and in unit 5 (belg) and other undefined units has no weight; yield is NA.
	Plots of 0.001 to 0.02 'timad' have impossible yields; the areas may have been entered in ha. Yield is NA.
	For several crops on one plot it is not certain that the area is that of the crop.
	The unit code of fruit production is taken to be the same as for the other crops (1 = quintal).
	The questionnaire in the dataset is that of the endline survey (October 2013).
"

notes <- "
	One record per household, season, plot and crop: up to 7 in the meher season (2010), 6 in the belg season (2011), and 4 fruit crops.
	Area in timad (0.25 ha; 4 timad per ha in the data) and production in quintal (100 kg), or in bags of 25 or 80 kg if labelled so.
	Yield is NA for areas below 0.005 ha and for impossible yields; see the limits in the script.
	For fruits, yield is given for sole crops with an area only.
	Hanfets is a mixture of barley and wheat; the crop is 'barley;wheat'.
	Where the name of the crop and the crop code differ, the name was used.
	Interview dates are in the Ethiopian calendar (21 Sene to 5 Hamle 2003), that is 28 June to 12 July 2011.
	The abstract has '28th April to 12th'; this should be 28 June to 12 July.
	Planting dates were not recorded; planting_date is the year of the season.
	Variety and seed source are per household for potato and sweetpotato, for the belg season.
	Coordinates are those of the main town of the woreda.
	TLU: cattle 0.7, sheep and goats 0.1 (Jahnke 1982); draft animals are not included because the species is not reported.
	Production of 999 or 9999, fallow plots and unidentified crops were removed.
	NOT PROCESSED
	Production used for seed, consumption and other purposes; value of fruit sold.
	Technical assistance received, off-farm income, assets.
	Vitamin A knowledge, food frequency and dietary diversity.
"

	uri <- "doi:10.21223/P3/KZ2MLL"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; CIAT; GIZ",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "09142011  Data for Baseline Nutrition Project Tigray-1.dta"]
	# codes, and the same table with labels
	r1a <- haven::read_dta(f)
	r <- as.data.frame(haven::zap_labels(r1a))
	rl <- haven::as_factor(r1a)

### crops
	# names as written; "Cabbage" and "Onion" codes were also used for mixed barley and wheat, tomato, groundnut and legume
	crops <- c("potato", "sweetpotato", "maize", "wheat", "barley", "teff", "sorghum", "common bean", "chickpea", "faba bean", "millet", "pea", "enset", "cabbage", "onion",
		"tomato", "carrot", "chili pepper", "lentil", "none", "beetroot", "lettuce", "cotton", "fenugreek", "garlic", "barley;wheat", "barley;wheat", "groundnut", "finger millet",
		"sesame", "sorghum", "flax", "grass pea", "legume")
	miscoded <- c("BARLY/WHEAT" = "barley;wheat", "MIXED WHEAT AND BARLY" = "barley;wheat", "GROUND NUT" = "groundnut", "TOMATO" = "tomato", "LEGUME" = "legume")

	# stack the crops of a season
	d1 <- lapply(1:7, function(i) data.frame(
		hhid = as.character(r$HHNO),
		season = "meher",
		plot = r[[paste0("PLOT_M_", i)]],
		code = r[[paste0("CROP_M_", i)]],
		name = toupper(trimws(r[[paste0("CNAME_M_", i)]])),
		area = r[[paste0("AREA_M_", i)]],
		decides = r[[paste0("WD_M_", i)]],
		production = r[[paste0("TPROD_M_", i)]],
		sold = r[[paste0("SOLD_M_", i)]],
		# quintal, bag ("kasa") of 25 kg, sack of 80 kg
		kg = c(100, NA, NA, NA, 25, 80)[match(r[[paste0("UPROD_M_", i)]], 1:6)]
	))
	d2 <- lapply(1:6, function(i) data.frame(
		hhid = as.character(r$HHNO),
		season = "belg",
		plot = r[[paste0("PLOT_B_", i)]],
		code = r[[paste0("CROP_B_", i)]],
		name = toupper(trimws(r[[paste0("CROPN_B_", i)]])),
		area = r[[paste0("AREA_B_", i)]],
		decides = r[[paste0("WDD_B_", i)]],
		production = r[[paste0("TPROD_B_", i)]],
		sold = r[[paste0("SOLD_B_", i)]],
		# in this season the bag of 25 kg has code 6; 5 is not defined
		kg = c(100, NA, NA, NA, NA, 25)[match(r[[paste0("UPROD_B_", i)]], 1:6)]
	))
	d <- do.call(rbind, c(d1, d2))
	d$crop <- crops[d$code]
	i <- which(d$name %in% names(miscoded) & d$code %in% c(14, 15))
	d$crop[i] <- miscoded[d$name[i]]
	d <- d[which(d$crop != "none"), ]
	d$planting_date <- ifelse(d$season == "meher", "2010", "2011")

	fruits <- c("prickly pear", "apple", "banana", "orange", "mango", "guava", "papaya", "citron", "white sapote", "lemon", "avocado", "peach")
	d3 <- lapply(1:4, function(i) data.frame(
		hhid = as.character(r$HHNO),
		crop = ifelse(toupper(r[[paste0("FRUIT_", i)]]) == "COFFEE", "coffee", fruits[r[[paste0("CPCR_", i)]]]),
		plot = paste0("fruit", i),
		area = r[[paste0("FT_A", i)]],
		intercropped = c(FALSE, TRUE)[match(r[[paste0("ITCR_", i)]], 0:1)],
		trees = r[[paste0("NOTP_", i)]],
		production = r[[paste0("PRT_", i)]],
		sold = r[[paste0("QTTS_", i)]],
		kg = ifelse(r[[paste0("UOPR_", i)]] %in% 1, 100, NA)
	))
	d3 <- do.call(rbind, d3)
	d3 <- d3[!is.na(d3$crop), ]
	# 30000 banana plants on 0.75 ha is an error
	d3$trees[which(d3$trees %in% c(0, 990, 999, 30000))] <- NA
	d <- carobiner::bindr(d, d3)

	# missing values
	d$area[which(d$area == 999 | d$area == 0)] <- NA
	d$production[which(d$production %in% c(0, 999, 9999))] <- NA
	d$sold[which(d$sold %in% c(999, 9999))] <- NA

	# timad to ha
	d$field_size <- d$area / 4
	d$tree_density <- ifelse(d$field_size < 0.005, NA, d$trees / d$field_size)
	d$yield <- d$production * d$kg / d$field_size
	d$yield[which(d$field_size < 0.005 | d$intercropped)] <- NA
	# impossible yields: dry grain, seed and fiber above 8 t/ha (maize 12), other crops above 100 t/ha
	grain <- c("wheat", "barley", "teff", "sorghum", "common bean", "chickpea", "faba bean", "millet", "pea", "lentil", "cotton", "fenugreek", "barley;wheat", "groundnut", "finger millet",
		"sesame", "flax", "grass pea", "legume")
	limit <- ifelse(d$crop %in% grain, 8000, ifelse(d$crop == "maize", 12000, 100000))
	d$yield[which(d$yield > limit)] <- NA

	d$crop_amount_sold <- d$sold * d$kg
	# more sold than produced
	d$crop_amount_sold[which(d$sold > d$production)] <- NA
	# the plot number is missing for some crops
	d$field_id <- ifelse(is.na(d$plot), NA, paste(d$hhid, ifelse(is.na(d$season), "", d$season), d$plot, sep = "-"))
	d$field_id <- gsub("--", "-", d$field_id)
	# husband, wife, son, (daughter), husband and wife
	d$farmer_gender <- c("male", "female", "male", "female", "both")[match(d$decides, 1:5)]

	parts <- c(potato = "tubers", sweetpotato = "roots", carrot = "roots", beetroot = "roots", onion = "bulbs", garlic = "bulbs", cabbage = "leaves", lettuce = "leaves", tomato = "fruit",
		"chili pepper" = "fruit", maize = "grain", wheat = "grain", barley = "grain", teff = "grain", sorghum = "grain", millet = "grain", "finger millet" = "grain", "barley;wheat" = "grain",
		groundnut = "pod", cotton = "bolls")
	d$yield_part <- unname(parts[d$crop])
	d$yield_part[d$crop %in% c("common bean", "chickpea", "faba bean", "pea", "lentil", "fenugreek", "sesame", "flax", "grass pea", "legume")] <- "seed"
	d$yield_part[is.na(d$yield_part)] <- "fruit"
	d$yield_isfresh <- TRUE

### potato and sweetpotato varieties (belg season)
	pother <- toupper(trimws(r$E5JA))
	pother <- ifelse(grepl("KNOW", pother) | pother == "", "unknown", carobiner::fix_name(pother, "title"))
	psrc <- r[, paste0("E6", LETTERS[1:6])] == 1
	psrc[is.na(psrc)] <- FALSE
	ssrc <- r[, paste0("E13", LETTERS[1:5])] == 1
	ssrc[is.na(ssrc)] <- FALSE
	joinsrc <- function(x, src) apply(x, 1, function(u) if (any(u)) paste(unique(src[u]), collapse = ";") else NA)
	dv <- data.frame(
		hhid = as.character(r$HHNO),
		crop = rep(c("potato", "sweetpotato"), each = nrow(r)),
		season = "belg",
		variety = c(ifelse(!is.na(r$E5B), "Jalene", ifelse(!is.na(r$E5C), "Gudene", ifelse(!is.na(r$E5J), pother, NA))),
			ifelse(r$E11D %in% 1, "Guntute", ifelse(r$E11H %in% 1, "unknown", NA))),
		variety_type = c(rep(NA, nrow(r)), c("non-OFSP", "OFSP")[ifelse(r$E7A == 1, r$E9A, NA) + 1]),
		seed_source = c(joinsrc(psrc, c("own farm", "farmer", "farmer outside village", "farmer", "market", "NGO or extension")),
			joinsrc(ssrc, c("own farm", "farmer", "farmer outside village", "purchased", "NGO or extension")))
	)
	d <- merge(d, dv, by = c("hhid", "crop", "season"), all.x = TRUE)

### household
	keb <- carobiner::fix_name(as.character(rl$A03B), "title")
	village <- carobiner::fix_name(as.character(rl$A04A), "title")
	village[village %in% c("01", "02", "03")] <- NA
	timad <- r[, c("C6", "C7", "C9", "C11", "C12", "C15")] / 4
	dh <- data.frame(
		hhid = as.character(r$HHNO),
		adm2 = c("Debubawi", "Misraqawi", "Mehakelegnaw")[r$A01B],
		adm3 = c("Hintalo Wajirat", "Ganta Afeshum", "Hawzen", "Tanqua Abergele", "Kola Temben")[r$A02B],
		location = keb,
		site = village,
		survey_group = c("participant", "control")[r$FARMTYPE],
		# the first day of the Ethiopian year 2003 is 11 September 2010; months have 30 days
		interview_date = as.character(as.Date("2010-09-11") + 30 * (r$A09B - 1) + r$A09A - 1),
		hh_size = as.integer(rowSums(!is.na(r[, grep("^FM_SEX_", names(r))]))),
		# household head
		sex = c("male", "female")[r$FM_SEX_1 + 1],
		age = as.numeric(r$AGE_01),
		civil_status = c("married", "single", "divorced", "widowed")[r$MSTT_01],
		occupation = c("farmer", "housewife", "handicraft", "trader", "teacher")[r$MOC_01],
		education = c("illiterate", "read and write", rep("primary", 7), rep("secondary", 4), rep("post-secondary", 3))[r$EDL_01 + 1],
		cooperative_member = rowSums(r[, grep("^MOFG_", names(r))] == 1, na.rm = TRUE) > 0,
		farmland_owned = timad$C6,
		cropland_used = timad$C11,
		cropland_rentedin = timad$C7 + timad$C9,
		grassland = timad$C12,
		land_irrigated = timad$C15,
		electricity = r$C17 == 1,
		TLU = r$C1 * 0.7 + (r$C2 + r$C3) * 0.1
	)
	stopifnot(!anyDuplicated(dh$hhid))
	d <- merge(d, dh, by = "hhid", all.x = TRUE)

### location
	# woreda towns: Adi Gudem, Adigrat, Hawzen, Yechila, Abiy Addi
	geo <- data.frame(
		adm3 = c("Hintalo Wajirat", "Ganta Afeshum", "Hawzen", "Tanqua Abergele", "Kola Temben"),
		longitude = c(39.51, 39.462, 39.43, 38.98, 39.0),
		latitude = c(13.25, 14.277, 13.98, 13.28, 13.62),
		geo_source = c("LLM memory", "GeoNames", "LLM memory", "LLM memory", "LLM memory")
	)
	d <- merge(d, geo, by = "adm3", all.x = TRUE)
	d$country <- "Ethiopia"
	d$adm1 <- "Tigray"
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 25000

	d$survey_year <- 2011L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# woreda by season
	d$trial_id <- gsub("_NA$", "", paste(d$adm3, d$season, sep = "_"))

	d[c("plot", "code", "name", "area", "decides", "production", "sold", "kg", "trees")] <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
