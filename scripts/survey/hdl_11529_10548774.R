# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_type: position in the landscape; upland, medium land or low land (checked: soil_drainage, aspect)

carob_script <- function(path) {

"
Rice yield gaps and nitrogen-use efficiency in the Northwestern Indo-Gangetic Plains of India: Evidence based insights from heterogeneous farmers’ practices

A large database of individual farmer field data (n = 4,107) for rice production in the Northwestern Indo- Gangetic Plains of India was used to decompose rice yield gaps and to investigate the scope to reduce nitrogen (N) inputs without compromising yields. Stochastic frontier analysis was used to disentangle efficiency and resource yield gaps, whereas data on rice yield potential in the region were retrieved from the Global Yield Gap Atlas to estimate the technology yield gap. Rice yield gaps were small (ca. 2.7 t ha-1, or 20% of potential yield, Yp) and mostly attributed to the technology yield gap (ca. 1.8 t ha-1, or ca. 15% of Yp). Efficiency and resource yield gaps were negligible (less than 5% of Yp in most districts). Small yield gaps were associated with high input use, particularly irrigation water and N, for which small yield responses were observed. N partial factor productivity (PFP-N) was 45-50 kg grain kg-1 N for fields with efficient N management and approximately 20% lower for the fields with inefficient N management. Improving PFP-N appears to be best achieved through better matching of N rates to the variety types cultivated and by adjusting the amount of urea applied in the 3rd split in correspondance with the amount of diammonium-phosphate applied earlier in the season. Future studies should assess the potential to reduce irrigation water without compromising rice yield and to broaden the assessment presented here to other indicators and at the cropping systems level.
"

issues <- "
	GY_kgpha is a crop cut (at 14% moisture) for 1182 fields. For the other 3613 fields it is not the yield reported by the farmer,
	but a value predicted from it with a regression (478 + 0.90 * reported yield; r = 0.997 between the two).
	The quadrat is 2 x 2 m. For 84 fields the size is 2 (and 0, 1 and 7 for three fields), but the yield in the file is computed with 4 m2 for all, and gives normal yields.
	The area unit is kattha for 14 farms and decimal for 2; these are not used in Punjab and Haryana, and the areas are not processed for these farms.
	The amount of manure (76 fields; 1000 to 50000) has no unit. It is taken as kg/acre, as the other inputs.
	The amount of zinc is taken as zinc sulphate with 21% Zn. It can also be the monohydrate with 33% Zn.
	Age of the farmer above 100 (six farmers; e.g. 451 and 4543) and household sizes above 50 (three) are set to NA.
	The season is Boro/Rabi for 43 fields and the year is 2019 or 2021 for 9, but all were sown in May or June 2020 and harvested from September to November 2020.
	The products Daman gold (insecticide), Ultra (fungicide), Avtaar crystal and Valor-32 (herbicide) are 'unknown'. They were matched with
	beauveria bassiana, mancozeb, clodinafop and pendimethalin, but that could not be confirmed.
	hhid is the key of the record. 29 farmers have two fields (same name and phone number, which are not used here), but these cannot be linked without these data.
"

notes <- "
	yield is the crop cut (crop_cut is TRUE; 14% moisture) or the yield reported by the farmer in kg/acre (crop_cut is FALSE).
	fwy_total is the weight of the sun dried bundles (grain and straw) of the crop cut.
	hhid had the name of the enumerator; that was removed.
	Zn_fertilizer was the amount of zinc sulphate in kg/acre, and 0.01 if none was used. P and K were 0.04 and 0.08 kg/ha if none was used (0.1 in the file).
	adm2 is the district (it was the block; that is now adm3).
	planting_date is the date of the nursery (date_tpr; the mean is 18 May and nurseries are about 30 days) or of direct seeding; 
	transplanting_date is computed with the days in the nursery. The harvest date was missing for the crop cuts and the sowing date for direct seeded rice.
	All herbicides, insecticides and fungicides are used, and not only the first one.
	The five fields of farms with a rice area of zero were removed before; they are now included.
	NOT PROCESSED: bulk density, soil carbon, pH, texture, temperature, radiation and rain. These are from gridded data (ISRIC, ERA5, CHIRPS; see the paper) and not
	observed on the fields. Also not processed: the rice area of the farm, amounts of pesticides (g or ml of product per acre), labour (unit not clear),
	costs of tillage, labour, irrigation and harvest, fallow duration, and the questions about COVID.
"

	uri <- "hdl:11529/10548774"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICAR;IARI;CIMMYT;CSSRI;BISA",
		publication = "doi:10.1016/j.fcr.2021.108328",
		project = NA,
		carob_date = "2026-05-15",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		carob_LLM = "Claude Opus 5.6",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Rice yield gaps and nitrogen-use efficiency in the Northwestern.xlsx"]
	r <- carobiner::read.excel(f, sheet = "kk9 - Copy", na = c("", "NA"), col_types = "text")
	r <- data.frame(r, check.names=FALSE)
	names(r) <- gsub("Main_Group.consent_yes.", "", names(r))

	# acre to ha; other units are not used in this region
	acre <- ifelse(grepl("Acre", r$land_units.unit), 0.404686, NA)
	quad <- as.numeric(r$bg2.quad_1.grain_weight1)
	cropcut <- !is.na(quad)

	# days in the nursery, days from sowing to herbicide, and number of times: 0.1 is used for zero
	nursery <- as.numeric(r$nursery_days)
	nursery[nursery < 1] <- NA
	# sowing date of the nursery, or day of the year if the rice was direct seeded
	sown <- as.numeric(r$bg5.date_tpr)
	sown <- as.Date(ifelse(sown < 40000, NA, sown), origin="1899-12-30")
	dsr <- as.Date(as.numeric(r$bg5.date_dsr), origin="1899-12-30")
	i <- is.na(sown)
	sown[i] <- dsr[i]
	harvest <- ifelse(cropcut, r$bg2.date_har, r$date_harvest)
	village <- ifelse(is.na(r$bg1.location_select.village_oth), r$bg1.location_select.village, r$bg1.location_select.village_oth)
	age <- as.numeric(r$bg3.hh_age)
	size <- as.numeric(r$bg3.hh_memTotal)

	d <- data.frame(
		hhid = gsub("uuid:", "", r$KEY),
		country = "India",
		adm1 = r$state,
		adm2 = r$district,
		adm3 = ifelse(r$bg1.location_select.block == "Others", r$bg1.location_select.block_oth, r$bg1.location_select.block),
		location = carobiner::fix_name(village, "title"),
		latitude = round(as.numeric(r$Latitude), 5),
		longitude = round(as.numeric(r$Longitude), 5),
		geo_from_source = TRUE,
		interview_date = as.character(as.Date(as.numeric(r$survey_date), origin="1899-12-30")),
		survey_year = 2020L,
		on_farm = TRUE,
		is_survey = TRUE,
		age = ifelse(age > 100 | age < 15, NA, age),
		education = tolower(r$bg3.hh_edu),
		hh_size = ifelse(size > 50, NA, size),
		farmland_owned = as.numeric(r$land_units.land_owned) * acre,
		farmland_rentedin = as.numeric(r$land_units.land_rented) * acre,
		farmland = as.numeric(r$land_units.total_land) * acre,
		cropland_used = as.numeric(r$land_units.total_culitland) * acre,
		land_type = c(High="upland", Medium="medium land", Low="low land")[r$land_info_1.land_type],
		soil_texture = c(Heavy="clay", Medium="medium", Light="sand")[r$land_info_1.soil_type],
		season = "kharif",
		crop = "rice",
		variety = ifelse(r$name_variety == "Others", r$bg5.variety_name_other, r$name_variety),
		variety_type = c(HYV="improved", Hybrid="hybrid", "Traditional/ Local"="landrace")[r$bg5.type_variety],
		previous_crop = c(wheat="wheat", Bajra="pearl millet", "Green manuring"="green manure", Sunflower="sunflower", Tamato="tomato",
			Vegitable="vegetable")[r$land_info_1.crop_beforeRice],
		flooded = c("Continuous flooding"=TRUE, "Deep water"=TRUE, "Multiple drainage"=FALSE, "Rain fed"=FALSE)[r$land_info_1.water_regime],
		planting_date = as.character(sown),
		transplanting_days = nursery,
		transplanting_date = as.character(sown + nursery),
		harvest_date = as.character(as.Date(as.numeric(harvest), origin="1899-12-30")),
		planting_method = c("Random transplanted"="transplanting", "Transplanted in line"="transplanting", "Machine transplanted puddled"="transplanting",
			"Machine transplanted unpuddled'"="transplanting", "DSR broadcasted"="broadcasting", "DSR line sowing"="line sowing")[r$bg5.crop_estab],
		planting_implement = c("Random transplanted"="manual", "Transplanted in line"="manual", "Machine transplanted puddled"="transplanter",
			"Machine transplanted unpuddled'"="transplanter")[r$bg5.crop_estab],
		land_prep_times = as.integer(r$till_number),
		# kg/acre to kg/ha
		seed_rate = as.numeric(r$total_seed) * 2.4711,
		seed_source = tolower(ifelse(r$bg5.seed_source == "Others", r$bg5.seed_source_oth, r$bg5.seed_source)),
		seed_treatment = c(Yes="unknown", No="none")[r$seed_treat],
		OM_used = r$manure_group.manure == "Yes",
		OM_type = ifelse(is.na(r$manure_group.type_manure), "none", paste0("farmyard manure (", tolower(r$manure_group.type_manure), ")")),
		OM_amount = as.numeric(r$manure_group.total_fym) * 2.4711,
		fertilizer_used = r$inorganic_applied == "yes",
		N_splits = as.integer(r$urea_splits),
		irrigated = r$bg8.irrigation == "Yes",
		irrigation_number = as.integer(r$irri_number),
		well_type = ifelse(is.na(r$irri_machineGround), NA, "tube well"),
		weed_severity = tolower(r$weed_density),
		weeding_done = r$weed_conMethod != "Not any",
		weeding_method = c(Manual="manual", "Herbicide Manual"="manual;herbicide", Herbicide="herbicide", "Not any"="none")[r$weed_conMethod],
		weeding_times = as.integer(as.numeric(r$manual_weeding)),
		herbicide_used = grepl("Herbicide", r$weed_conMethod),
		herbicide_times = as.integer(as.numeric(r$herbicide_times)),
		herbicide_cost = as.numeric(r$herbicideprice_perha),
		insecticide_used = r$bg9.insect_used == "yes",
		insecticide_times = as.integer(as.numeric(r$insecticide_times)),
		insecticide_cost = as.numeric(r$insecticide_costperha),
		fungicide_used = r$bg9.fungi_used == "yes",
		fungicide_times = as.integer(as.numeric(r$fungicide_times)),
		currency = "INR",
		crop_cut = cropcut,
		yield = ifelse(cropcut, as.numeric(r$GY_kgpha), as.numeric(r$yield_self) * 2.4711),
		yield_part = "grain",
		yield_moisture = ifelse(cropcut, 14, NA),
		yield_isfresh = TRUE,
		# kg in 4 m2
		fwy_total = as.numeric(r$bg2.quad_1.bundle_weight1) * 2500
	)
	d$trial_id <- d$hhid
	d$OM_amount[!d$OM_used] <- 0

	src <- r$bg8.irrgation_grp.irri_source
	src <- cbind(ifelse(grepl("Canal", src), "canal", ""), ifelse(grepl("River", src), "river", ""), ifelse(grepl("Pond", src), "pond", ""),
		ifelse(grepl("Groundwater", src), "groundwater", ""), ifelse(grepl("Others", src), "unknown", ""))
	d$irrigation_source <- apply(src, 1, \(i) paste(i[i != ""], collapse=";"))
	energy <- r$bg8.irrgation_grp.irri_sourceEnergy
	d$irrigation_lifting <- paste0(ifelse(grepl("Diesel", energy), "diesel pump;", ""), ifelse(grepl("Electricity", energy), "electric pump;", ""))
	d$irrigation_lifting <- gsub(";$", "", d$irrigation_lifting)
	d$irrigation_lifting[d$irrigation_lifting == ""] <- "gravity"

	# tillage
	till <- r$bg5.tillage_type
	method <- cbind(ifelse(grepl("puddler", till), "puddled", ""), ifelse(grepl("disc|tyne", till), "harrowing", ""), ifelse(grepl("rotavator", till), "rotovating", ""),
		ifelse(grepl("strip", till), "strip tillage", ""))
	d$land_prep_method <- apply(method, 1, \(i) paste(i[i != ""], collapse=";"))
	d$land_prep_method[d$land_prep_method == ""] <- ifelse(grepl("no_tillage", till[d$land_prep_method == ""]), "none", "unknown")

	# Fertilizer in kg/acre. NA, 0, 0.01 and 0.1 are used if a fertilizer was not used
	k <- data.frame(urea=r$total_urea, DAP=r$total_dap, KCl=r$total_MOP, SSP=r$total_SSP, ZnSO4=r$total_Zinc, NPK=r$total_NPK)
	k <- sapply(k, as.numeric)
	k[is.na(k) | k < 0.2] <- 0
	k <- k * 2.4711
	d$fertilizer_type <- apply(k, 1, \(i) paste(colnames(k)[i > 0], collapse=";"))
	d$fertilizer_type <- paste0(d$fertilizer_type, ifelse(grepl("others", r$fert_group.inorganic_name), ";unknown", ""))
	d$fertilizer_type <- gsub("^;", "", d$fertilizer_type)
	d$fertilizer_type[!d$fertilizer_used] <- "none"
	d$fertilizer_amount <- rowSums(k)
	d$N_fertilizer <- k[, "urea"] * 0.46 + k[, "DAP"] * 0.18
	d$P_fertilizer <- k[, "DAP"] * 0.201 + k[, "SSP"] * 0.07
	d$K_fertilizer <- k[, "KCl"] * 0.498
	d$S_fertilizer <- k[, "SSP"] * 0.12 + k[, "ZnSO4"] * 0.11
	d$Zn_fertilizer <- k[, "ZnSO4"] * 0.21
	# the grade of NPK is not known
	d[k[, "NPK"] > 0, c("N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA

	herb <- c("butachlor"="Butachlor|Machete", "pretilachlor"="Pretilachlor|Rifit|Rift", "bispyribac-sodium"="Nominee", "pyrazosulfuron"="Pyrazosulfuron",
		"pendimethalin"="Pendimethalin|Stump", "glyphosate"="Glyphosate", "thiobencarb"="Thiobencarb", "unknown"="AVTAAR|VALOR|others")
	insect <- c("pymetrozine"="PYMETROZINE", "chlorantraniliprole"="Fertera|Coragen|Chlorantraniliprole|Ampligo", "cartab"="Cartap|Mortar",
		"thiamethoxam"="Thiamethoxam", "flubendiamide"="Flubendiamide", "lambda-cyhalothrin"="lambda cyhalothrin|Ampligo", "buprofezin"="Buprofezin",
		"fipronil"="Fipronil", "acephate"="Acephate", "chlorpyrifos"="Chloropyriphos", "cypermethrin"="cypermethrin", "bifenthrin"="Bifenthrin",
		"imidacloprid"="Imidacloprid|Imidachloprid", "dinotefuran"="Dinotefuran", "triflumezopyrim"="Triflumezopyrim", "carbofuran"="Furadan|Carbofuran",
		"ethiprole"="Ethiprole", "tefluthrin"="Tefluthrin", "thiocyclam"="Thiocyclam", "emamectin benzoate"="Emamectin", "indoxacarb"="Indoxacarb",
		"unknown"="Others|Daman")
	fungi <- c("azoxystrobin"="Azoxystrobin", "difenoconazole"="Difenoconazole", "thifluzamide"="thiflizamide", "propiconazole"="Propiconazole|Pramiconazole",
		"tebuconazole"="Tebuconazole", "trifloxystrobin"="Trifloxystrobin", "picoxystrobin"="Picoxystrobin", "validamycin"="Validamycin", "hexaconazole"="Hexaconazole",
		"thiophanate-methyl"="Thiophanate", "mancozeb"="Mancozeb", "copper oxychloride"="Copper oxychloride", "tricyclazole"="tricyclazole",
		"carbendazim"="Bavistin|Carbendazim", "unknown"="Ultra|Others")
	# all products that were used on a field
	products <- function(names, known) {
		x <- apply(r[, names], 1, \(i) paste(i[!is.na(i)], collapse=" "))
		m <- sapply(names(known), \(i) ifelse(grepl(known[i], x), i, ""))
		m <- apply(m, 1, \(i) paste(i[i != ""], collapse=";"))
		m[m == ""] <- NA
		m
	}
	d$herbicide_product <- products(c("herbicide_name", "herbicide_name.1", "herbicide_name.2"), herb)
	d$herbicide_product[!d$herbicide_used] <- "none"
	d$insecticide_product <- products(c("insect_name", paste0("insect_name.", 1:6)), insect)
	d$insecticide_product[!d$insecticide_used] <- "none"
	d$fungicide_product <- products(c("fungi_name", "fungi_name.1", "fungi_name.2"), fungi)
	d$fungicide_product[!d$fungicide_used] <- "none"
	timing <- r[, c("herbicide_time", "herbicide_time.1", "herbicide_time.2")]
	timing[timing == "0.1"] <- NA
	d$herbicide_timing <- apply(timing, 1, \(i) paste(i[!is.na(i)], collapse=";"))
	d$herbicide_timing[d$herbicide_timing == ""] <- NA

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
