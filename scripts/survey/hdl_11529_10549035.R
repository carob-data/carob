# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_type: position in the landscape; upland, medium land or lowland (checked: soil_drainage, aspect)
# residue_burnt: logical, the residue of this crop was burnt after harvest (checked: previous_crop_burnt; that is for the previous crop)
## NEW VALUES
# insecticide_product: endrin

carob_script <- function(path) {

"
Landscape diagnostic survey data of rice production practices and yield of 2019 and 2020 from Nepal's Terai

The objective of the Landscape Diagnostic Survey (LDS) for rice is to bridge the existing data-gap around current production practices of rice, and also to help in evidence-based planning. The LDS is designed in a way that data is collected from randomly selected farmers spread uniformly within the Feed the Future (FtF) districs. Data has been collected from farmers largest rice plot for 2019, 2020 main (kharif) season . Survey questionnaire captures all production practices applied by farmers from land preparation to harvesting, including detailed sections on fertilizer use, weed control and irrigation application. Data is captured through electronically enabled Open Data Kit (ODK) tool on mobile phone or tablet.

The sample size for this survey in 2019 is 2917 households, and 2122 households for 2020. The inputs use were asked for largest rice grown plots as farms may have multiple plots and inputs use might be different in different plots.
"

issues <- "
	Phosphorus_kg_ha is 0.46 * DAP and Potassium_kg_ha is 0.60 * MoP, so these are P2O5 and K2O.
	For 26 fields (22 in Pyuthan) the largest plot is much larger than all the rice and all the cropland of the farm (e.g. 200 and 3 ropani).
	The field size and the rates that are computed with it (seed, fertilizer, organic matter, costs) are NA. The yield (4000 to 8000 kg/ha) is as reported.
	Seed rates above 500 kg/ha (six fields; e.g. 3500 kg on 0.43 ha) are impossible; set to NA.
	MoP is 106 kg on 0.07 ha for hhid 24572319 (1590 kg/ha), and ZnSO4 is 300 kg on 0.23 and 0.33 ha for hhid 26048419 and 26058419; set to NA.
	The unit for farmyard manure is quintal, but some farmers must have given kg. The amount was not multiplied by 100 if it would be more than 100 t/ha.
	Household size of 1056100, 21600 tillage operations, and more than 160 irrigations are set to NA.
	Seed and rice prices that are not possible (below 5 NPR/kg; rice above 100 and seed above 1500 NPR/kg) are set to NA.
	Crop cuts of more than 15 t/ha (six quadrats) are set to NA. A quadrat of 103 m2 must be 10 m2, and one of 16 m2 must be 1 m2.
	The season is boro or chaite for five fields that were sown in May or June and harvested in October to December; season is kharif.
	The active ingredient of many products (e.g. super killer, 245 times; forca, theron) is not known; 'super killer' is no longer taken as carbofuran.
	The rice yield reported by the farmers has a weak correlation with the yield in the crop cuts (r = 0.24).
"

notes <- "
	The yield is reported by the farmer (production of the largest plot divided by its area). For 661 fields there are
	also crop cuts, of one to three quadrats. These are in the long data (rep is the quadrat).
	P_fertilizer and K_fertilizer were 2.3 and 1.2 times too high because they were not converted from P2O5 and K2O.
	The seed price was divided by the amount of seed, but the price in the data is per kg.
	The name of the variety was 'other' for 2456 fields; the name that was specified is now used.
	The question about burning residue is about the rice that was harvested, not about the previous crop.
	Endrin was matched to dimethoate, Coragen to emamectin benzoate, Karate to cypermethrin, Metacid to oxydemeton-methyl, and Nuvan to monocrotophos.
	All fertilizers, herbicides, insecticides and fungicides are used, and not only the first one.
	Areas are in local units; these are divided by local_to_ha (30 kattha, 1.5 bigha, 20 ropani, or 15 hal ko melo per ha).
	planting_date is the date of the nursery. herbicide_timing is in days after transplanting.
	Coordinates have two decimals. Two that are far outside of the district (Kailari, and one in Kapilvastu) were replaced.
	NOT PROCESSED: the labor for each activity (no unit), costs of harvesting, transport and organic matter, prices of fertilizer,
	fallow duration, timing of fertilizers and pesticides, depth of tubewells (well or groundwater, and the unit are not clear),
	GPS altitude (-163 to 1078 m), and what the farmer will grow after rice.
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
		carob_LLM = "Claude Opus 5.6",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Nepal Rice LDS dataset (2019,2020) anonymized.csv"]
	r <- read.csv(f, na.strings=c("", "NA"))

	# area of the largest plot, for which the inputs were asked
	ha <- r$surveyed_plot / r$local_to_ha
	i <- r$surveyed_plot > (1.2 * r$total_cultivated_land) & r$surveyed_plot > (1.2 * r$total_crop_cult_area)
	ha[i] <- NA

	d <- data.frame(
		record_id = 1:nrow(r),
		hhid = as.character(r$UID),
		trial_id = as.character(r$UID),
		country = "Nepal",
		adm1 = carobiner::fix_name(r$adm_1, "title"),
		adm2 = carobiner::fix_name(r$adm_2, "title"),
		adm3 = carobiner::fix_name(r$adm_3, "title"),
		latitude = r$latitude,
		longitude = r$longitude,
		geo_from_source = TRUE,
		geo_uncertainty = 800,
		# either "Jan 12, 2021" or "19-Feb-20"
		interview_date = as.character(as.Date(r$collection_date, "%b %d, %Y")),
		survey_year = r$Year,
		on_farm = TRUE,
		is_survey = TRUE,
		farmer_gender = tolower(r$sex),
		age = r$age,
		education = gsub("_", " ", tolower(r$edu)),
		hh_size = r$total_members,
		farmland = r$total_landholding / r$local_to_ha,
		cropland = r$total_cultivated_land / r$local_to_ha,
		field_size = ha,
		market_distance = r$market_distance,
		land_type = tolower(r$drainage_class),
		soil_texture = c(Heavy="clay", Medium="medium", Light="sand")[r$soil_texture],
		season = "kharif",
		crop = "rice",
		variety = ifelse(tolower(r$variety_name) %in% c("other", NA), r$variety_name_other, r$variety_name),
		variety_type = c(Hybrid="hybrid", Improved="improved", "Traditiona/Local"="landrace", Unknown=NA)[r$variety_type],
		planting_date = as.character(as.Date(ifelse(is.na(r$planting_date_dsr), r$date_nursery_estd, r$planting_date_dsr), "%d/%m/%Y")),
		transplanting_days = r$transplanting_day,
		harvest_date = as.character(as.Date(r$harvest_date, "%d/%m/%Y")),
		harvest_method = c(combine="combine harvester", manual="manual", reaper="reaper")[r$harvest_method],
		residue_prevcrop_used = r$residue_retained == "yes",
		residue_burnt = r$crop_residue_burnt == "yes",
		land_prep_method = c("Conventional Tillage"="conventional;puddled", "Reduced Tillage"="reduced tillage;not puddled")[r$tillage_method],
		land_prep_times = as.integer(ifelse(r$total_tillage_times > 20, NA, r$total_tillage_times)),
		land_prep_cost = r$tillage_cost_ce / ha,
		planting_method = c("Random transplanted"="transplanting", "Manual line transplanted"="transplanting",
			"Machine transplanted puddled"="transplanting", "DSR broadcasted"="broadcasting", "dsr_line_sowing"="line sowing")[r$ce_method],
		planting_implement = c("Random transplanted"="manual", "Manual line transplanted"="manual",
			"Machine transplanted puddled"="transplanter")[r$ce_method],
		seed_rate = r$seed_amount / ha,
		seed_price = r$seed_cost,
		seed_source = gsub("_", " ", tolower(ifelse(r$seed_source == "Other", r$seed_source_other, r$seed_source))),
		seed_treatment = c(yes="unknown", no="none")[r$seed_treatment],
		OM_used = r$organic_fert_applied != "Not_applied",
		lime = ifelse(r$apply_lime == "yes", r$qty_lime / ha, 0),
		fertilizer_used = r$apply_minfert == "yes",
		N_fertilizer = r$Nitrogen_kg_ha,
		irrigated = r$irrigation_done == "yes",
		irrigation_number = as.integer(ifelse(r$irrigation_times > 160, NA, r$irrigation_times)),
		irrigation_source_distance = ifelse(r$distace_from_water_src > 10000, NA, r$distace_from_water_src),
		irrigation_lifting = c(diesel="diesel pump", electricity="electric pump", kerosene="motorized pump", petrol="petrol pump", solar="solar pump")[r$pump_energy_src],
		pump_power = r$pump_hp * 0.746,
		well_type = ifelse(is.na(r$tubewell_type), NA, "tube well"),
		flooded = c("Continuous Flooding"=TRUE, "Deepwater"=TRUE, "Multiple Drainage"=FALSE, "Single Drainage"=FALSE, "Rainfed"=NA)[r$water_status],
		weed_severity = tolower(r$weed_density),
		weeding_done = r$weed_control == "yes",
		weeding_times = as.integer(rowSums(r[, c("manual_weeding_times", "mechanical_weeding_times")], na.rm=TRUE)),
		herbicide_used = grepl("Herbicide", r$weed_control_method),
		herbicide_times = as.integer(r$herbicide_times_applied),
		herbicide_timing = apply(r[, paste0("herbicide_timing_das_", 1:3)], 1, \(i) paste(trimws(i[!is.na(i)]), collapse=";")),
		herbicide_cost = r$herbicide_total_cost / ha,
		insecticide_used = r$insecticide_applied == "yes",
		insecticide_times = as.integer(r$insecticide_times_applied),
		insecticide_cost = r$insecticide_cost / ha,
		fungicide_used = r$fungicide_applied == "yes",
		fungicide_times = as.integer(r$fungicide_times_applied),
		fungicide_cost = r$cost_of_fungicide / ha,
		yield = r$yield_calc_lp,
		yield_part = "grain",
		yield_isfresh = TRUE,
		crop_cut = FALSE,
		crop_price = r$avg_farm_gate_price,
		currency = "NPR"
	)

	i <- grepl("-", r$collection_date)
	d$interview_date[i] <- as.character(as.Date(r$collection_date[i], "%d-%b-%y"))
	d$N_fertilizer[is.na(ha)] <- NA
	d$hh_size[d$hh_size > 100] <- NA
	d$seed_rate[d$seed_rate > 500] <- NA
	d$seed_price[d$seed_price < 5 | d$seed_price > 1500] <- NA
	d$crop_price[d$crop_price < 5 | d$crop_price > 100] <- NA
	d$herbicide_timing[d$herbicide_timing %in% c("", "2400")] <- NA
	d$transplanting_days[d$transplanting_days == 3500] <- 35
	d$transplanting_date <- as.character(as.Date(d$planting_date) + d$transplanting_days)

	# weeding with a tool or by hand
	d$weeding_method <- ifelse(d$weeding_done, r$weed_control_method, "none")
	d$weeding_method <- gsub(" ", ";", gsub("Manual", "manual", gsub("Herbicide", "herbicide", gsub("mechanical_weeder", "mechanical", d$weeding_method))))

	# Fertilizer. The amounts are kg for the largest plot, and NA if a type was not used
	r$total_mop_applied[r$UID == 24572319] <- NA
	r$total_znso4_applied[r$UID %in% c(26048419, 26058419)] <- NA
	k <- cbind(urea=r$total_urea_applied, DAP=r$total_dap_applied, KCl=r$total_mop_applied, ZnSO4=r$total_znso4_applied, other=r$total_other_fert_applied)
	used <- cbind(urea=grepl("Urea", r$chem_fert_applied), DAP=grepl("DAP", r$chem_fert_applied), KCl=grepl("Potash", r$chem_fert_applied),
		ZnSO4=grepl("Zinc", r$chem_fert_applied), other=grepl("Others", r$chem_fert_applied))
	k[!used] <- 0
	other <- tolower(r$chem_fert_applied_others)
	ssp <- grepl("ssp|super", other)
	other <- ifelse(ssp, "SSP", ifelse(grepl("^sul|^sup", other), "S", ifelse(grepl("borax", other), "Borax", ifelse(is.na(other), "", "unknown"))))
	# elemental P and K
	d$P_fertilizer <- (k[, "DAP"] * 0.201 + ifelse(ssp, k[, "other"] * 0.07, 0)) / ha
	d$K_fertilizer <- k[, "KCl"] * 0.498 / ha
	d$Zn_fertilizer <- k[, "ZnSO4"] * 0.21 / ha
	d$fertilizer_amount <- rowSums(k) / ha
	d$fertilizer_type <- apply(cbind(ifelse(used[, 1:4], rep(colnames(used)[1:4], each=nrow(used)), ""), other), 1, \(i) paste(i[i != ""], collapse=";"))
	d$fertilizer_type[!d$fertilizer_used] <- "none"
	basal <- rowSums(r[, c("amt_urea_basal", "amt_dap_basal")], na.rm=TRUE) > 0
	top <- sapply(1:3, \(i) rowSums(r[, paste0("td", i, c("_amt_urea", "_amt_dap"))], na.rm=TRUE) > 0)
	d$N_splits <- as.integer(basal + rowSums(top))

	# organic matter in quintal
	om <- rowSums(r[, c("fym_applied_qty", "qty_compost", "qty_om")], na.rm=TRUE)
	kg <- which(om * 100 / ha > 100000)
	om[-kg] <- om[-kg] * 100
	d$OM_amount <- om / ha
	om <- r$organic_fert_applied
	d$OM_type <- paste0(ifelse(grepl("FYM", om), "farmyard manure;", ""), ifelse(grepl("Compost", om), "compost;", ""), ifelse(grepl("Market", om), "unknown;", ""))
	d$OM_type <- gsub(";$", "", d$OM_type)
	d$OM_type[!d$OM_used] <- "none"

	src <- r$source_of_irrigation
	d$irrigation_source <- gsub("Others", "unknown", gsub("Ground_Water", "groundwater", src))
	d$irrigation_source <- gsub(" ", ";", tolower(d$irrigation_source))
	d$irrigation_source[!d$irrigated] <- "none"
	d$irrigation_cost <- ifelse(r$total_irrigation_cost <= 1, 0, r$total_irrigation_cost) / ha

	# previous crop. The names in "other" can have more than one crop
	prv <- tolower(ifelse(r$previous_crop == "Others", r$name_of_other_previous_crop, r$previous_crop))
	crops <- c(wheat="wheat", maize="maize", lentil="lentil|masuro", mustard="mustard|sarso|tori", rapeseed="rapeseed", rice="^rice|dhan$|dhaan|chaite", 
		"mung bean"="mung|moong", sugarcane="sugarcane", "grass pea"="khesar|khesad", potato="potato", chickpea="chick ?pea", "berseem clover"="berse|bershee|beeshe",
		linseed="linseed", sunflower="sunflower", vegetable="vegetable|cucumber|garlic|coriander", "green manure"="green manure|dhaincha", none="fallow|nothing")
	prv <- sapply(names(crops), \(i) ifelse(grepl(crops[i], prv), i, ""))
	d$previous_crop <- apply(prv, 1, \(i) paste(i[i != ""], collapse=";"))
	d$previous_crop[d$previous_crop == ""] <- ifelse(is.na(r$previous_crop[d$previous_crop == ""]), NA, "unknown")

	# all products that were used, in one long vector
	P <- tolower(unlist(r[, paste0("herbicide_name_", 1:3)]))
	P <- ifelse(grepl("gold|nomimee|hold|gokd|nomine|nominogol", P), "bispyribac-sodium", P)
	P <- ifelse(grepl("2,4-d|24d|24 d|2 ,4 -d|2,4 d|2,4d|2 4 d|2 4d|2,4- d|2,4 - d|24, d|2 4  d| 2|2-4,d|2-4d|23d|24", P), "2,4-D", P)
	P <- ifelse(grepl("pendameth|pendemith|pendimeth|pendemethy", P), "pendimethalin", P)
	P <- carobiner::fix_name(P)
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
	P[P == "chloropyrifos"] <- NA
	P[P %in% c("error", "h", "yy")] <- "unknown"
	P <- matrix(trimws(P), nrow=nrow(r))
	d$herbicide_product <- apply(P, 1, \(i) paste(unique(i[!is.na(i) & i != ""]), collapse=";"))
	d$herbicide_product[d$herbicide_product == ""] <- NA
	d$herbicide_product[d$herbicide_used %in% FALSE] <- "none"

	# all products that were used, in one long vector
	P <- tolower(unlist(r[, paste0("insecticide_name_", 1:8)]))
	P <- carobiner::fix_name(P)
	P <- gsub("not known|don't know|dont know|don know|don't  know|dont know for gabaro|dont know \\+ vitamin|don't no|unk|unknown|unkown|unknowm|unknowwn|unkniwn|unkbown|unknosn|unknoen|ukown|rtff|xxx|aaaaaaa|cccc|ccccc|yu|farsaaa", "unknown", P)
	P <- gsub("chloropyriphos|chloripyriphos|chloropyrifos|chloropyriphous|chloro pyrifos|chloro|cholripyriphos|choripyriphos|choloropyriphos", "chlorpyrifos", P)
	P <- gsub("cypermethirin|cypermethene|cypermethin|cypermethrim|cypermethrine|cyper methrin|cypemethrin|alphamethrin|alphamethrine", "cypermethrin", P)
	P <- gsub("chloropyriphos 50% \\+cypermethrin 5%|chloropyriphos\\+ cypermethrin|chloropyriphos 50%\\+ cypermethrin 5%|chloropyriphos 50ec 50%\\+ cypermethrin 5%|cyber methrin chloro pyrifos|cypermethrin and chloropyriphus|chloropyriphous and cypermethrin|chloropyrifos 50% \\+ cypermethin 5% ec|surya neural|surya neurol|surya neurel|ki-top|keetop|ketop|kitop|kit up|kit  up|kitup|kitoph|kitopth|kicyper|ki cyper", "chlorpyrifos;cypermethrin", P)
	P <- gsub("imidachloprid|imidachloropid|imidachorpid|imidachlorpid", "imidacloprid", P)
	P <- gsub("cartap hydrochloride 4% gr|cartap hydrochloride|cartap|cartab|kartap|kartop|kirtap", "cartap", P)
	P <- gsub("thimet|thimate|thiamate|thymate|thyamte|thimet z|phorate", "phorate", P)
	P <- gsub("furadon|furadan|firadon|feradon|ferrodon|ferradon|feuraden|frradon|phridon|pheradone", "carbofuran", P)
	P <- gsub("rogor|roger|rogen|rogar|tafgor dimethoate", "dimethoate", P)
	P <- gsub("thiodan|thiodon", "endosulfan", P)
	P <- gsub("enrin|indrin|indirin|endrin", "endrin", P)
	P <- gsub("endocell", "endosulfan", P)
	P <- gsub("lambdacyhalothrin|lambda cyhalothrin 5%ec", "lambda-cyhalothrin", P)
	P <- gsub("flash \\(quinalphos 25% ec\\)|flash", "quinalphos", P)
	P <- gsub("corajen|corazin|quorazin|foragen", "chlorantraniliprole", P)
	P <- gsub("thiamethoxam a.i. 25%", "thiamethoxam", P)
	P <- gsub("profenofos \\+ cypermethrin|profex super|super profax", "profenofos;cypermethrin", P)
	P <- gsub("karate", "lambda-cyhalothrin", P)
	P <- gsub("tiger|tiger-50|tiger505|tiger 505|rhino505|rhino 505|allfighter|alfighter|fighter|commando|blaster|bullet|katar", "cypermethrin", P)
	P <- gsub("organic jhol|cow urine", "unknown", P)
	P[grepl("cypermethrin \\@cypermethrin|cypermethrin / cholopryiphus|chlorpyrifos.*cypermethrin|cypermethrin.*chlorpyrifos|cobra|surya|cyber methrin", P)] <- "chlorpyrifos;cypermethrin"
	P[grepl("cypermethrin\\(cypermethrin\\)|cyper 10|cypermethrin 10|cypermethrin 25|dollar cypermethrin|super cypermethrin|hitler", P)] <- "cypermethrin"
	P[grepl("^4g$|hydrochloride 4g|cartap hydrochloride|kitap|kitok|kitnasak|kritab|trishul", P)] <- "cartap"
	P[grepl("hunter|imatin|imidachlor", P)] <- "imidacloprid"
	P[grepl("kala sona|kalasona|hara sona|harasona|harya sona|kill?dan|kill?don", P)] <- "carbofuran"
	P[grepl("killer|superk", P)] <- "unknown"
	P[grepl("metasystox", P)] <- "oxydemeton-methyl"
	P[grepl("metacid|metacil|metacin|metazed|madasid|medasid", P)] <- "methyl parathion"
	P[grepl("nuvan|noorant|nurani", P)] <- "dichlorvos"
	P <- gsub("ampligo", "chlorantraniliprole;lambda-cyhalothrin", P)
	P <- gsub("gammaxine|gammaxone", "lindane", P)
	P[P == "polo"] <- "diafenthiuron"
	# Exclude fungicides/herbicides mis-entered in insecticide column
	P[P %in% c("thiram", "nominee gold", "nomine gold", "nomnigold", "butachlor")] <- NA
	P <- gsub("505|55%nagraj|555|alkora|allmicro|androxyl|anth 505|anth505|anumayat|anuwhite|barud|bio z plus|borer ko|carbail|cobrq|current|dollar|doller|etno|farisdal|farsa|feratex|forca|forret|g-sunami|g sunami|gabaro|gsubami|gsunami|hilter|karmain|khanjar|killesker|king clear|kingclear|kingstar|kriship|lara|lethal|marshall|max power|meeraquaran|metaxy|multi plus|multipluz|naag|naag 505|naag 555|naag raj|naagraj|nag plush|nag555|nagmani|nagplush|nagrag|nagraj|nagraj \\(safex\\)|nagraj 50|nagraj 50%|nagraj 55|nagraj 55%|perfect super|pharsa|profenofos|rager|razor|safax|sap|satisfy|setisfy|sonapayal|spot|sticker, 500 bn|stop|sunami|super 505|super clear|super d|super ki ller|super perfect|superclear|superkiler|superkillar|superkillef|suposh d|theron|unknown - liquid \\+ powder|unknwon|unknownl", "unknown", P)
	P[P == "unknownl"] <- "unknown"
	P[grepl("505|55 percent|chlor.*(cyper|unknown)|ki top", P)] <- "chlorpyrifos;cypermethrin"
	P[grepl("^chlo?ro?p.*phus$|^choropyr|^chlorpyrifos 50%$", P)] <- "chlorpyrifos"
	P[grepl("cyperm[er]", P) & !grepl("chlor|unknown|profenofos|;", P)] <- "cypermethrin"
	P[grepl("imid|immida|admire", P)] <- "imidacloprid"
	P[grepl("choragem", P)] <- "chlorantraniliprole"
	P[grepl("phoret", P)] <- "phorate"
	P[grepl("kirtab", P)] <- "cartap"
	P[P == "mancozeb"] <- NA
	P[grepl("unknown", P) & !grepl(";", P)] <- "unknown"
	P[P %in% c("0", "alvan", "bjjh", "brast", "carbine", "error", "gsueh", "jagromin", "karmay", "do not know", "same", "tt", "superaka", "meraqualine+ustaj")] <- "unknown"
	P <- matrix(trimws(P), nrow=nrow(r))
	d$insecticide_product <- apply(P, 1, \(i) paste(unique(i[!is.na(i) & i != ""]), collapse=";"))
	d$insecticide_product[d$insecticide_product == ""] <- NA
	d$insecticide_product[d$insecticide_used %in% FALSE] <- "none"

	# all products that were used, in one long vector
	P <- tolower(unlist(r[, paste0("fungicide_name_", 1:2)]))
	P <- carobiner::fix_name(P)
	P <- gsub("bavistin|bebistin|bevistin|bevistine|karbendazim", "carbendazim", P)
	P <- gsub("diathane|diathane-45|dm 45|mencozeb|menkozeb", "mancozeb", P)
	P <- gsub("hexaconazole 5% sc|hexaconazole 5%ec|hexaconazolee|hexagonazole|hexaconazol(?!e)", "hexaconazole", P, perl = TRUE)
	P <- gsub("kasugamaisin|kasugamysin|kasukamycin|kasukamycine", "kasugamycin", P)
	P <- gsub("don't know|dont know|don't  know|n/a|saaff|saf|saff|shitmar|truf|tuflex|xxx|hegjha|hexja|hexjachlonajol|hexacholonajol", "unknown", P)
	P[P %in% c("mancozeb carbedazium", "mancozeb, csrbanazim")] <- "mancozeb;carbendazim"
	# Exclude insecticide mis-entered in fungicide column
	P[grepl("cypermethrin", P)] <- NA
	P[P == "ty"] <- "unknown"
	P <- matrix(trimws(P), nrow=nrow(r))
	d$fungicide_product <- apply(P, 1, \(i) paste(unique(i[!is.na(i) & i != ""]), collapse=";"))
	d$fungicide_product[d$fungicide_product == ""] <- NA
	d$fungicide_product[d$fungicide_used %in% FALSE] <- "none"

	# coordinates that are not in the district
	i <- which(d$adm3 == "Kailari" & d$longitude > 83)
	d$latitude[i] <- 28.66
	d$longitude[i] <- 80.81
	j <- which(d$adm2 == "Kapilvastu" & d$longitude < 82)
	d$latitude[j] <- 27.63
	d$longitude[j] <- 82.84
	d$geo_from_source[c(i, j)] <- FALSE
	d$geo_source <- NA
	d$geo_source[i] <- "median of the fields in Kailari"
	d$geo_source[j] <- "median of the fields in Kapilvastu"
	d$geo_uncertainty[i] <- 15000
	d$geo_uncertainty[j] <- 40000

	# crop cuts; weight in kg and area in m2
	r$area_quad_1[r$area_quad_1 == 103] <- 10
	r$area_quad_1[r$area_quad_1 == 16] <- 1
	dlong <- data.frame(
		record_id = d$record_id,
		rep = rep(1:3, each=nrow(r)),
		plot_area = c(r$area_quad_1, r$area_quad_2, r$area_quad_3),
		yield = c(r$grain_weight_quad_1, r$grain_weight_quad_2, r$grain_weight_quad_3),
		yield_moisture = c(r$moist_quad_1, r$moist_quad_2, r$moist_quad_3),
		crop_cut = TRUE,
		harvest_date = as.character(as.Date(r$cropcut_date, "%b %d, %Y"))
	)
	dlong$yield <- dlong$yield * 10000 / dlong$plot_area
	dlong$yield[dlong$yield > 15000] <- NA
	dlong <- dlong[!is.na(dlong$yield), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
