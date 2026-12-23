# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Landscape diagnostic survey data of rice production practices and yield of 2019 and 2020 from Nepal's Terai

The objective of the Landscape Diagnostic Survey (LDS) for rice is to bridge the existing data-gap around current production practices of rice, and also to help in evidence-based planning. The LDS is designed in a way that data is collected from randomly selected farmers spread uniformly within the Feed the Future (FtF) districs. Data has been collected from farmers largest rice plot for 2019, 2020 main (kharif) season . Survey questionnaire captures all production practices applied by farmers from land preparation to harvesting, including detailed sections on fertilizer use, weed control and irrigation application. Data is captured through electronically enabled Open Data Kit (ODK) tool on mobile phone or tablet.

The sample size for this survey in 2019 is 2917 households, and 2122 households for 2020. The inputs use were asked for largest rice grown plots as farms may have multiple plots and inputs use might be different in different plots.
"

issues <- "
	A few rows have very high K_fertilizer (up to 954 kg/ha) or Zn_fertilizer (up to 270 kg/ha elemental Zn from znso4_kg_ha) as reported in the source; kept as reported.
	Elemental Zn_fertilizer assumes standard South Asian agricultural ZnSO4.7H2O (21% Zn) applied to znso4_kg_ha.
"

notes <- "
	All land areas in local land units (llu: kattha, Bigha, Ropani, Hal_Ko_Melo) are converted to hectares via area / local_to_ha; largest-plot inputs (seed, FYM/compost in quintals * 100, lime, fertilizers) are normalized by surveyed_plot_ha.
	yield uses yield_calc_lp (largest-plot yield in kg/ha) as reported; Chaite season is mapped to 'spring'.
	Duduwa coordinates were replaced with municipality centroid (28.01 N, 81.67 E; geo_from_source = FALSE) due to erroneous GPS readings, and transplanting_days == 3500 corrected to 35.
	Misclassified insecticides entered in the herbicide/fungicide columns (carbofuran, phorate, diafenthiuron/polo, cypermethrin) are excluded from herbicide/fungicide_product.
"

	uri <- "hdl:11529/10549035"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "CIMMYT; IRRI",
		publication = NA,
		project = NA,
		carob_date = "2026-05-31",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 95
	)

	f2 <- ff[basename(ff) == "Nepal Rice LDS dataset (2019,2020) anonymized.csv"]
	r2 <- read.csv(f2, na = "")

	# Convert local land units to ha using local_to_ha (local units per hectare)
	plot_ha <- r2$surveyed_plot / r2$local_to_ha
	plot_ha[!is.na(plot_ha) & plot_ha <= 0] <- NA
	# FYM and compost quantities are in quintals (1 quintal = 100 kg) on the largest plot
	om_kg <- ifelse(is.na(r2$fym_applied_qty) & is.na(r2$qty_compost), NA_real_,
		rowSums(r2[, c("fym_applied_qty", "qty_compost")], na.rm = TRUE) * 100)
	fert_cols <- c("total_urea_applied", "total_dap_applied", "total_mop_applied", "total_znso4_applied")
	fert_kg <- ifelse(rowSums(!is.na(r2[, fert_cols])) == 0, NA_real_, rowSums(r2[, fert_cols], na.rm = TRUE))

	d <- data.frame(
		hhid = as.character(r2$UID),
		country = "Nepal",
		adm1 = carobiner::fix_name(r2$adm_1, "title"),
		adm2 = carobiner::fix_name(r2$adm_2, "title"),
		adm3 = carobiner::fix_name(r2$adm_3, "title"),
		latitude = as.numeric(r2$latitude),
		longitude = as.numeric(r2$longitude),
		farmer_gender = tolower(trimws(r2$sex)),
		age = as.numeric(r2$age),
		education = trimws(r2$edu),
		season = carobiner::replace_values(tolower(trimws(r2$survey_season)), "chaite", "spring", must_have = FALSE),
		crop = "rice",
		crop_cut = grepl("yes", tolower(r2$cropcut_done)),
		farmland = r2$total_landholding / r2$local_to_ha,
		cropland = r2$total_cultivated_land / r2$local_to_ha,
		field_size = plot_ha,
		previous_crop = ifelse(is.na(r2$previous_crop), r2$name_of_other_previous_crop, r2$previous_crop),
		soil_texture = tolower(trimws(r2$soil_texture)),
		variety = ifelse(is.na(r2$variety_name), r2$variety_name_other, r2$variety_name),
		variety_type = tolower(trimws(r2$variety_type)),
		land_prep_method = gsub("conventional tillage", "conventional", tolower(trimws(r2$tillage_method))),
		planting_method = trimws(r2$ce_method),
		planting_date = as.character(as.Date(ifelse(is.na(r2$planting_date_dsr), r2$date_nursery_estd, r2$planting_date_dsr), "%d/%m/%Y")),
		transplanting_days = as.numeric(r2$transplanting_day),
		seed_rate = r2$seed_amount / plot_ha,
		seed_price = ifelse(!is.na(r2$seed_cost) & !is.na(r2$seed_amount) & r2$seed_amount > 0, r2$seed_cost / r2$seed_amount, NA_real_),
		seed_source = trimws(r2$seed_source),
		seed_treatment = trimws(r2$seed_treatment),
		OM_type = tolower(trimws(r2$organic_fert_applied)),
		OM_amount = om_kg / plot_ha,
		lime = r2$qty_lime / plot_ha,
		fertilizer_used = grepl("yes", tolower(r2$apply_minfert)),
		fertilizer_type = gsub(" ", ";", trimws(r2$chem_fert_applied)),
		fertilizer_amount = fert_kg / plot_ha,
		N_fertilizer = as.numeric(r2$Nitrogen_kg_ha),
		P_fertilizer = as.numeric(r2$Phosphorus_kg_ha),
		K_fertilizer = as.numeric(r2$Potassium_kg_ha),
		Zn_fertilizer = as.numeric(r2$znso4_kg_ha) * 0.21, # ZnSO4.7H2O (~21% Zn)
		irrigated = grepl("yes", tolower(r2$irrigation_done)),
		irrigation_number = as.integer(r2$irrigation_times),
		weeding_method = trimws(r2$weed_control_method),
		herbicide_times = as.integer(r2$herbicide_times_applied),
		herbicide_product = tolower(ifelse(is.na(r2$herbicide_name_1) & !is.na(r2$herbicide_name_2), r2$herbicide_name_2,
		                           ifelse(is.na(r2$herbicide_name_1) & !is.na(r2$herbicide_name_3), r2$herbicide_name_3, r2$herbicide_name_1))),
		herbicide_cost = as.numeric(r2$herbicide_total_cost) / plot_ha,
		insecticide_used = grepl("yes", tolower(r2$insecticide_applied)),
		insecticide_times = as.integer(r2$insecticide_times_applied),
		insecticide_product = tolower(r2$insecticide_name_1),
		fungicide_used = grepl("yes", tolower(r2$fungicide_applied)),
		fungicide_product = tolower(ifelse(is.na(r2$fungicide_name_1), r2$fungicide_name_2, r2$fungicide_name_1)),
		fungicide_times = as.integer(r2$fungicide_times_applied),
		previous_crop_burnt = ifelse(is.na(r2$crop_residue_burnt), NA, grepl("yes", tolower(r2$crop_residue_burnt))),
		harvest_date = as.character(as.Date(r2$harvest_date, "%d/%m/%Y")),
		yield = as.numeric(r2$yield_calc_lp),
		currency = "NPR",
		on_farm = TRUE,
		is_survey = TRUE,
		yield_part = "grain",
		yield_isfresh = TRUE,
		geo_from_source = TRUE
	)

	# Standardize fertilizer_type
	d$fertilizer_type <- gsub("Urea", "urea", d$fertilizer_type)
	d$fertilizer_type <- gsub("Others", "unknown", d$fertilizer_type)
	d$fertilizer_type <- gsub("Zinc", "ZnSO4", d$fertilizer_type)
	d$fertilizer_type <- gsub("Potash", "KCl", d$fertilizer_type)

	# Standardize herbicide_product
	d$herbicide_product <- ifelse(grepl("gold|nomimee|hold|gokd|nomine|nominogol", d$herbicide_product), "bispyribac-sodium", d$herbicide_product)
	d$herbicide_product <- ifelse(grepl("2,4-d|24d|24 d|2 ,4 -d|2,4 d|2,4d|2 4 d|2 4d|2,4- d|2,4 - d|24, d|2 4  d| 2|2-4,d|2-4d|23d|24", d$herbicide_product), "2,4-D", d$herbicide_product)
	d$herbicide_product <- ifelse(grepl("pendameth|pendemith|pendimeth|pendemethy", d$herbicide_product), "pendimethalin", d$herbicide_product)
	P <- carobiner::fix_name(d$herbicide_product)
	P <- gsub("not known|unknown|unknosn|unknow|unknowin|unkown|unknwon|unknowm|unlnown|unknowb|umknown|don't know|dont know|don't known|don't no|dont known|do not know|donot know|rft|ddndnfn|aaaaa|ggggg|\\?+", "unknown", P)
	P <- gsub("killer|hunter|round up|hunder", "glyphosate", P)
	P <- gsub("^paraquat$", "paraquat dichloride", P)
	P <- gsub("butachor|butac$|buta$|butahlor|butacholor|butacholr|betachlor|betqchlor|butqchlor|butachl9r|butachlot|butachlor50|butachlore|butaclor|butaclore|butacolor|butacolore|butacoloue|pbutachlor|anuchlor|anup|dhanucolor|suryachlor|agni|agnipath|machete|macheti|machheti|maechete|mechete|mecheti|mechit|metiche|machaiti", "butachlor", P)
	P <- gsub("racer.*|razor|saffire|alfit|allfit|hifit.*|preetilachlor|preetichlor|pretichlor|preticlor|pretichloelr|protichlor|protilachlor|petri|petriclor|petrichlor|petrilachlor|petrilaclor|petilaclor|pectichlor|pectilachlor|pectilaclor|pertilachlor|craze.*|dawn.*|shivalik.*", "pretilachlor", P)
	P <- gsub("atrazin|atrzine|atrazine and twister", "atrazine", P)
	P <- gsub("pendamithalin", "pendimethalin", P)
	P <- gsub("king clean.*", "simetryn", P)
	P <- gsub("^2$|aunknown|don't|don't kno|dont|dont 3|unknown- khar|unknown \\+ vitamin|unknwo|delet|delete|particular|^un$", "unknown", P)
	P <- gsub("atrazinee", "atrazine", P)
	P <- gsub("buta hlor|butachlor \\(butachlor\\)|butachlor \\+dap|butachlor%|butachlor,dhanachlor|bytavhkor|paitalcholor", "butachlor", P)
	P <- gsub("preti|pretilachlor 50% ec|pretilachlor 50%ec \\(pretilachlor\\)", "pretilachlor", P)
	P <- gsub("oryzostar, bispyribac sodium|adora", "bispyribac-sodium", P)
	P <- gsub("basalin|besalin", "fluchloralin", P)
	P <- gsub("glavoside|dolphine", "glyphosate", P)
	P <- gsub("hactor|hectar|niko", "nicosulfuron", P)
	P <- gsub("hira|heera", "2,4-D, 2-ethylhexyl ester", P)
	P <- gsub("lurma|kaal", "2,4-D, diethanolamine salt", P)
	P <- gsub("rager", "carfentrazone-ethyl", P)
	P <- gsub("ram band", "picloram", P)
	P <- gsub("taghit|pretilachlorlachlor", "pretilachlor", P)
	P <- gsub("tarzan", "atrazine", P)
	P <- gsub("agent|anu poison|chips|green label|greenlevel|hirs|india|jorak|zorac|lungra|machette from panjab|multiplex|nora|pad|priyanka|weed mar|weedmar|weed lethal|trisul chhap|suuth|roger|rocket|rezer", "unknown", P)
	# Exclude insecticides mis-entered in herbicide column (heptachlor, thimet/phorate, furadon/carbofuran, polo/diafenthiuron)
	P[grepl("heptachlor|thimet|thimate|furadon|carbofuran|phorate|^polo$", P)] <- NA
	d$herbicide_product <- trimws(P)

	# Standardize insecticide_product
	P <- carobiner::fix_name(d$insecticide_product)
	P <- gsub("not known|don't know|dont know|don know|don't  know|dont know for gabaro|dont know \\+ vitamin|don't no|unk|unknown|unkown|unknowm|unknowwn|unkniwn|unkbown|unknosn|unknoen|ukown|rtff|xxx|aaaaaaa|cccc|ccccc|yu|farsaaa", "unknown", P)
	P <- gsub("chloropyriphos|chloripyriphos|chloropyrifos|chloropyriphous|chloro pyrifos|chloro|cholripyriphos|choripyriphos|choloropyriphos", "chlorpyrifos", P)
	P <- gsub("cypermethirin|cypermethene|cypermethin|cypermethrim|cypermethrine|cyper methrin|cypemethrin|alphamethrin|alphamethrine", "cypermethrin", P)
	P <- gsub("chloropyriphos 50% \\+cypermethrin 5%|chloropyriphos\\+ cypermethrin|chloropyriphos 50%\\+ cypermethrin 5%|chloropyriphos 50ec 50%\\+ cypermethrin 5%|cyber methrin chloro pyrifos|cypermethrin and chloropyriphus|chloropyriphous and cypermethrin|chloropyrifos 50% \\+ cypermethin 5% ec|surya neural|surya neurol|surya neurel|ki-top|keetop|ketop|kitop|kit up|kit  up|kitup|kitoph|kitopth|kicyper|ki cyper", "chlorpyrifos;cypermethrin", P)
	P <- gsub("imidachloprid|imidachloropid|imidachorpid|imidachlorpid", "imidacloprid", P)
	P <- gsub("cartap hydrochloride 4% gr|cartap hydrochloride|cartap|kartap|kartop|kirtap", "cartab", P)
	P <- gsub("thimet|thimate|thiamate|thymate|thyamte|thimet z|phorate", "phorate", P)
	P <- gsub("furadon|furadan|firadon|feradon|ferrodon|ferradon|feuraden|frradon|phridon|pheradone", "carbofuran", P)
	P <- gsub("rogor|roger|rogen|rogar|tafgor dimethoate", "dimethoate", P)
	P <- gsub("thiodan|thiodon", "endosulfan", P)
	P <- gsub("enrin|indrin|indirin|endocell|endrin", "dimethoate", P)
	P <- gsub("lambdacyhalothrin|lambda cyhalothrin 5%ec", "lambda-cyhalothrin", P)
	P <- gsub("flash \\(quinalphos 25% ec\\)|flash", "quinalphos", P)
	P <- gsub("corajen|corazin|quorazin|foragen", "emamectin benzoate", P)
	P <- gsub("thiamethoxam a.i. 25%", "thiamethoxam", P)
	P <- gsub("profenofos \\+ cypermethrin|profex super|super profax", "profenofos;cypermethrin", P)
	P <- gsub("karate|tiger|tiger-50|tiger505|tiger 505|rhino505|rhino 505|allfighter|alfighter|fighter|commando|blaster|bullet|katar", "cypermethrin", P)
	P <- gsub("organic jhol|cow urine", "unknown", P)
	P[grepl("cypermethrin \\@cypermethrin|cypermethrin / cholopryiphus|chlorpyrifos.*cypermethrin|cypermethrin.*chlorpyrifos|cobra|surya|cyber methrin", P)] <- "chlorpyrifos;cypermethrin"
	P[grepl("cypermethrin\\(cypermethrin\\)|cyper 10|cypermethrin 10|cypermethrin 25|dollar cypermethrin|super cypermethrin|hitler", P)] <- "cypermethrin"
	P[grepl("^4g$|hydrochloride 4g|cartap hydrochloride|kitap|kitok|kitnasak|kritab|trishul", P)] <- "cartab"
	P[grepl("hunter|imatin|imidachlor", P)] <- "imidacloprid"
	P[grepl("kala sona|kalasona|hara sona|harasona|harya sona|killer|killdan|killdon|master killer|super killer|superkiller", P)] <- "carbofuran"
	P[grepl("metasystox|metacid|metacide|metacil|metacin|metazed|madasid|medasid", P)] <- "oxydemeton-methyl"
	P[grepl("nuvan|noorant|nurani", P)] <- "monocrotophos"
	P <- gsub("ampligo", "chlorantraniliprole;lambda-cyhalothrin", P)
	P <- gsub("gammaxine|gammaxone", "lindane", P)
	P[P == "polo"] <- "diafenthiuron"
	# Exclude fungicides/herbicides mis-entered in insecticide column
	P[P %in% c("thiram", "nominee gold", "nomine gold", "nomnigold", "butachlor")] <- NA
	P <- gsub("505|55%nagraj|555|alkora|allmicro|androxyl|anth 505|anth505|anumayat|anuwhite|barud|bio z plus|borer ko|carbail|cobrq|current|dollar|doller|etno|farisdal|farsa|feratex|forca|forret|g-sunami|g sunami|gabaro|gsubami|gsunami|hilter|karmain|khanjar|killesker|king clear|kingclear|kingstar|kriship|lara|lethal|marshall|max power|meeraquaran|metaxy|multi plus|multipluz|naag|naag 505|naag 555|naag raj|naagraj|nag plush|nag555|nagmani|nagplush|nagrag|nagraj|nagraj \\(safex\\)|nagraj 50|nagraj 50%|nagraj 55|nagraj 55%|perfect super|pharsa|profenofos|rager|razor|safax|sap|satisfy|setisfy|sonapayal|spot|sticker, 500 bn|stop|sunami|super 505|super clear|super d|super ki ller|super perfect|superclear|superkiler|superkillar|superkillef|suposh d|theron|unknown - liquid \\+ powder|unknwon|unknownl", "unknown", P)
	P[P == "unknownl"] <- "unknown"
	d$insecticide_product <- trimws(P)

	# Standardize fungicide_product
	P <- carobiner::fix_name(d$fungicide_product)
	P <- gsub("bavistin|bebistin|bevistin|bevistine|karbendazim", "carbendazim", P)
	P <- gsub("diathane|diathane-45|dm 45|mencozeb|menkozeb", "mancozeb", P)
	P <- gsub("hexaconazole 5% sc|hexaconazole 5%ec|hexaconazolee|hexagonazole|hexaconazol(?!e)", "hexaconazole", P, perl = TRUE)
	P <- gsub("kasugamaisin|kasugamysin|kasukamycin|kasukamycine", "kasugamycin", P)
	P <- gsub("don't know|dont know|don't  know|n/a|saaff|saf|saff|shitmar|truf|tuflex|xxx|hegjha|hexja|hexjachlonajol|hexacholonajol", "unknown", P)
	P[P %in% c("mancozeb carbedazium", "mancozeb, csrbanazim")] <- "mancozeb;carbendazim"
	# Exclude insecticide mis-entered in fungicide column
	P[grepl("cypermethrin", P)] <- NA
	d$fungicide_product <- trimws(P)

	# Previous crop, soil texture, planting method, OM_type
	d$previous_crop <- carobiner::replace_values(d$previous_crop, c("fallow", "Others"), c("none", "unknown"), must_have = FALSE)
	d$soil_texture <- carobiner::replace_values(d$soil_texture, c("heavy", "light"), c("clay", "sand"), must_have = FALSE)
	d$planting_method <- carobiner::replace_values(
		d$planting_method,
		c("Random transplanted", "Manual line transplanted", "DSR broadcasted", "Machine transplanted puddled", "dsr_line_sowing"),
		c("transplanting", "transplanting", "broadcasting", "mechanized", "line sowing"),
		must_have = FALSE
	)
	d$OM_type <- carobiner::replace_values(
		d$OM_type,
		c("compost fym", "fym compost", "compost market_available_organic_manure", "fym",
		  "fym market_available_organic_manure", "market_available_organic_manure", "not_applied"),
		c("compost;farmyard manure", "compost;farmyard manure", "compost;farmyard manure", "farmyard manure",
		  "farmyard manure", "farmyard manure", "none"),
		must_have = FALSE
	)

	d$transplanting_days[d$transplanting_days == 3500] <- 35
	duduwa <- grepl("Duduwa", d$adm3)
	d$latitude[duduwa] <- 28.01
	d$longitude[duduwa] <- 81.67
	d$geo_from_source[duduwa] <- FALSE
	d$trial_id <- paste(d$hhid, seq_len(nrow(d)), sep = "_")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
