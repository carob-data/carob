# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seeding_method: "dry" or "wet" direct seeding
# residue_management: what happened to the rice straw after harvest ("burned", "incorporated", "removed", "partly removed")
# water_regime: water regime of the field in the growing season, as reported by the farmer

## NEW VALUES
# herbicide_product: oxadiargyl
# insecticide_product: triazophos

carob_script <- function(path) {

"
Assessing alternative crop establishment methods with a sustainability lens in rice production systems of Eastern India

The dataset includes the raw data of the published manuscript https://doi.org/10.1016/j.jclepro.2019.118835.
"

issues <- "
	28 records were removed because they are copies, but it is not clear which of the copies is correct.
	Hizinc and Multiplex (micronutrients), and many pesticide brands (such as Super Killer, Classic, Pataka), were not identified.
	It is not clear whether the reported irrigation depths are in cm or in inches.
"

notes <- "
	Farm household survey in Puri district in Jan-Feb 2016, about the 2015 wet season. One rice plot for each household.
	Households were selected by crop establishment method: direct seeding, manual transplanting, and machine transplanting.
	The establishment method is the 'Targeted Technology', as in the paper; two records have another 'Selected Technology'.
	Yield is the harvest reported by the farmer / plot area. The authors used 0.4 ha for an acre, and that was kept.
	28 records were removed. They have the same method, age, men, area, variety and harvest as an earlier record.
	Three FID numbers were used for two households. hhid is the row number in the source file.
	The 'sowing date' of direct-seeded rice in the source is the emergence date if that was reported.
	planting_date is the sowing date (in the nursery if transplanted). It is 2015 if only the emergence date was reported.
	Dates were reported by month and week; the authors used day 4, 11, 18 and 26.
	N, P and K were computed from the products. K is higher than in the paper in 259 records; N differs in 8.
	The authors omitted the second product of the second topdressing (mostly KCl) in most records.
	Gromor is 28-28-0, as used by the authors. Anusara and Biozime are micronutrients or stimulants without N, P and K.
	Nutrient rates are NA if the amount or the name of a product is missing.
	Labour is in person-days, computed from the days reported for each activity. The authors replaced 19 values with a mean.
	plot_labour_hh and plot_labour_hired are for the whole plot. labour_cost is for hired labour, and NA if a wage is missing.
	equipment_cost is for machines and transport for land preparation, planting, harvesting and threshing.
	irrigation_amount is from the authors: 100 mm for each irrigation for puddling and 70 mm for each later irrigation.
	irrigation_number does not include irrigation of the nursery.
	Organic matter was reported in tractor loads; the authors used 1 t for a load. Amounts of more than 7 loads/acre are NA.
	rain is from land preparation to harvest, from weather stations.
	hh_size is the number of men, women and children; children were assumed to be 0 if not reported.
	Ages below 12 (4 to 6) and one of 455 were set to NA.
	farmland is owned, share-cropped and rented land. Share-cropped land is included in farmland_rentedin.
	Pesticide brand names were matched to active ingredients, allowing for spelling variants.
	Coordinates are centroids of village polygons, or of gram panchayats if the village was not found.
	NOT PROCESSED: straw yield, emissions, water productivity, total costs and profit (computed by the authors); amounts of pesticide products; and scores for food safety, health, child labour and women empowerment.
"

	uri <- "doi:10.7910/DVN/CA67UE"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = "doi:10.1016/j.jclepro.2019.118835",
		project = NA,
		design = "stratified random sampling of blocks and villages; purposive selection of households by crop establishment method",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Rdata_Sustainability indicators_Odisha data.xlsx"]
	r <- carobiner::read.excel(f, sheet="Sheet1", na=c("", "NA", "N.A."))
	r <- r[!is.na(r$FID), ]
	names(r) <- trimws(gsub("[[:space:]]+", " ", names(r)))
	r$row <- 1:nrow(r)

	# some households were entered two or three times, with small differences in spelling and other answers
	r <- r[!duplicated(r[, c("Targeted Technology", "Age", "MaleFamilyMember", "haRice area of selected patch", "Rice variety in this parcel", "Total fresh grain yield (kg)")]), ]

	area <- r[["haRice area of selected patch"]]
	tech <- r[["Targeted Technology"]]
	transplanted <- tech != "DSR"

	## dates. Excel dates were derived by the authors from the month and week
	sowing <- as.character(as.Date(r[["Rice transplanting or sowing date"]], origin="1899-12-30"))
	nursery <- as.character(as.Date(r[["Nursery establishment date"]], origin="1899-12-30"))
	month <- c(May="05", June="06", July="07", August="08")
	week <- c("1st week"="04", "2nd week"="11", "3rd week"="18", "4th week"="26")
	seeded <- paste("2015", month[r[["monthRice transplanting or sowing date month & week"]]], week[r[["weekRice transplanting or sowing date month & week"]]], sep="-")
	seeded[grepl("NA", seeded)] <- "2015"
	emerged <- paste("2015", month[r[["monthRice emergence date (for DSR/broadcasting) month & week"]]], week[r[["weekRice emergence date (for DSR/broadcasting) month & week"]]], sep="-")
	emerged[grepl("NA", emerged)] <- NA
	# one record has emergence before sowing
	seeded[which(!transplanted & nchar(seeded) > 4 & seeded > emerged)] <- "2015"

	d <- data.frame(
		hhid = as.character(r$row),
		location = r$Village,
		age = ifelse(r$Age < 12 | r$Age > 100, NA, r$Age),
		sex = tolower(r$Gender),
		education = c("Up to class 5"="class 1-5", "Class 5 to 10"="class 5-10", "Class 11-12"="class 11-12", "Graduate (BA/MA/PhD)"="graduate")[r$Education],
		hh_size = r$MaleFamilyMember + r$FemaleFamilyMember + ifelse(is.na(r$ChildrenFe), 0, r$ChildrenFe),
		farmland_owned = 0.4 * r[["OwnLand tenure of total land holding: (acre)"]],
		farmland_rentedin = 0.4 * rowSums(r[, c("ContractLand tenure of total land holding: (acre)", "RentedLand tenure of total land holding: (acre)")], na.rm=TRUE),
		farmland = r[["haTotal land holding of the farmer"]],
		crop = "rice",
		variety = r[["Rice variety in this parcel"]],
		field_size = area,
		planting_method = ifelse(transplanted, "transplanting", "direct seeding"),
		seeding_method = ifelse(transplanted, NA, "dry"),
		transplanting_method = unname(c("Manual transplanting (Random)"="manual", "MTR"="mechanized")[tech]),
		planting_implement = ifelse(transplanted, NA, ifelse(is.na(r[["11.Machine used for DSR"]]), NA, "seed drill")),
		planting_date = ifelse(transplanted, nursery, seeded),
		emergence_date = ifelse(transplanted, NA, emerged),
		transplanting_date = ifelse(transplanted, sowing, NA),
		harvest_date = as.character(as.Date(r[["Rice harvesting date"]], origin="1899-12-30")),
		yield = r[["Total fresh grain yield (kg)"]] / area,
		crop_price = r[["Grain price (per kg)"]],
		seed_rate = r[["Seed rate, kg per ha"]],
		seed_cost = r[["Seed cost, INR per ha"]],
		seed_price = r[["Seed price (per kg)"]],
		seed_source = tolower(r[["Seed source"]]),
		seed_treatment = tolower(r[["If yes, seed treatment with"]]),
		irrigation_number = as.integer(r[["Total Number of irrigation"]]),
		irrigation_amount = r[["1.Total depth of irrigation (mm)"]],
		irrigation_source = c("Ground water"="groundwater", "Surface water"="surface water", "Own borewell"="groundwater", "Specify (if any)"="unknown")[r[["21. Irrigation source"]]],
		irrigation_scheduling = c("AWD"="alternate wetting and drying", "Non-AWD"="farmer practice")[r[["22. Irrigation method"]]],
		water_regime = tolower(r[[grep("^e. Water regime.*301$", names(r))]]),
		rain = r[["2. Rainfall from the date of land preparation to rice harvest (mm)"]],
		OM_type = c("Compost"="compost", "FYM/Compost"="farmyard manure;compost", "Green manure"="green manure", "Straw"="straw")[r[[grep("^c. Type of organic", names(r))]]],
		OM_amount = 1000 * r[[grep("^c. Amount of organic.*298$", names(r))]],
		harvest_method = c("Combine Harvester"="combine harvester", "Manual Harvesting"="manual", "Reaper"="reaper")[r[["25. Method of harvesting"]]],
		residue_management = c("no. 1"="burned", "no. 2"="incorporated", "no. 3"="removed", "no. 4"="partly removed")[tolower(r[["27. Straw management"]])],
		previous_crop = c("Fallow"="none", "Pulses"="pulse", "Vegetables"="vegetable", "Rice with continuous flooding throughout season"="rice", "Rice with intermittent flooding"="rice")[r[[grep("crop before kharif", names(r))]]]
	)

	# managed land. It cannot be smaller than the rice plot
	i <- !is.na(d$farmland_owned)
	d$farmland[i] <- d$farmland_owned[i] + d$farmland_rentedin[i]
	d$farmland[d$farmland < (d$field_size - 0.01)] <- NA
	d$seed_treatment[d$seed_treatment %in% "chemical (name not known)"] <- "unknown chemical"
	d$seed_treatment[is.na(d$seed_treatment) & r[["Seed treatment"]] %in% "No"] <- "none"

	# variety names have different spellings
	v <- gsub("swarna masuri", "Swarna Masuri", d$variety, ignore.case=TRUE)
	v[v == "1018 (Gaytri)"] <- "1018"
	v[v == "Samalei and Poot"] <- "Samalei;Pooja"
	d$variety <- v

	rotation <- tolower(r[["Cropping-Pattern"]])
	crops <- c(paddy="rice", rice="rice", mung="mung bean", moong="mung bean", "green gram"="mung bean", "black *gram"="black gram", "ground *nut"="groundnut", vegetable="vegetable", vegatable="vegetable", potato="potato")
	d$crop_rotation <- apply(sapply(names(crops), \(i) ifelse(grepl(i, rotation), crops[i], NA)), 1, \(i) paste(unique(stats::na.omit(i)), collapse=";"))
	d$crop_rotation[d$crop_rotation == ""] <- NA

	## land preparation
	power <- r[, c("Power*5. First ploughing", "Power*6. First harrowing", "Power*7. Second harrowing", "Power*8. Rotovation", "Power*10. Puddling and planking")]
	names(power) <- c("ploughing", "harrowing", "double harrowing", "rotovating", "puddled")
	used <- !is.na(power) & power != "None"
	used[, "harrowing"] <- used[, "harrowing"] & !used[, "double harrowing"]
	d$land_prep_method <- apply(used, 1, \(i) paste(names(power)[i], collapse=";"))
	d$land_prep_traction <- apply(power, 1, \(i) paste(sort(unique(sub("^(2|4).*", "\\1 wheel tractor", tolower(i[!is.na(i) & i != "None"])))), collapse=";"))

	## irrigation. "Rainfed" fields were irrigated if there was at least one irrigation
	irrigated <- r[["Did you apply any irrigation during the rice growing period in the season?"]]
	d$irrigated <- (d$irrigation_number > 0) | (irrigated %in% "Yes")
	d$irrigation_number[d$irrigated & (d$irrigation_number == 0)] <- NA
	d$irrigation_amount[is.na(d$irrigation_number)] <- NA
	d$irrigation_source[!d$irrigated] <- "none"
	d$irrigation_scheduling[!d$irrigated] <- "none"

	## organic matter
	loads <- r[[grep("^c. Amount of organic.*297$", names(r))]]
	d$OM_used <- (r[["b. Did you apply any organic amendment?"]] %in% "Yes") | (loads > 0)
	d$OM_type[!d$OM_used] <- "none"
	d$OM_amount[(loads > 7) | (d$OM_used & (loads == 0))] <- NA

	## fertilizers. Product name and amount (kg) for each application
	k <- grep("Ferilizer name$", names(r))
	fert <- lapply(k, \(i) data.frame(
		row = r$row,
		product = r[[i]],
		kg = as.numeric(r[[grep("mount ?\\(kg\\)$", names(r)[i:length(r)])[1] + i - 1]]),
		minor = grepl("^(Zinc|Sulphur|Boron)", names(r)[i])
	))
	fert <- do.call(rbind, fert)
	fert <- fert[!(is.na(fert$product) & is.na(fert$kg)), ]
	# Hizinc and Multiplex are unidentified micronutrients
	products <- data.frame(
		product = c("Urea", "DAP", "MOP", "Gromor", "AmmoniumSulphate", "Zincsulphate", "Borax", "Anusara", "Biozime", "Hizinc", "Multiplex"),
		fertilizer_type = c("urea", "DAP", "KCl", "NP", "DAS", "ZnSO4", "Borax", "unknown", "unknown", "unknown", "unknown"),
		N = c(46, 18, 0, 28, 21, 0, 0, 0, 0, 0, 0),
		P = c(0, 46, 0, 28, 0, 0, 0, 0, 0, 0, 0) / 2.29,
		K = c(0, 0, 60, 0, 0, 0, 0, 0, 0, 0, 0) / 1.2051,
		S = c(0, 0, 0, 0, 24, 0, 0, NA, NA, NA, NA),
		Zn = c(0, 0, 0, 0, 0, 21, 0, NA, NA, NA, NA),
		B = c(0, 0, 0, 0, 0, 0, 11, NA, NA, NA, NA)
	)
	fert <- merge(fert, products, by="product", all.x=TRUE)
	fert$fertilizer_type[is.na(fert$fertilizer_type)] <- "unknown"
	nms <- c("N", "P", "K", "S", "Zn", "B")
	fert[nms] <- fert[nms] * fert$kg / 100
	# micronutrients do not affect N, P and K
	fert[fert$minor, c("N", "P", "K")] <- 0
	x <- merge(
		aggregate(fert[c("kg", nms)], fert["row"], sum),
		aggregate(fert["fertilizer_type"], fert["row"], \(i) paste(sort(unique(i)), collapse=";")), by="row")
	names(x)[2:8] <- c("fertilizer_amount", paste0(nms, "_fertilizer"))
	x$hhid <- as.character(x$row)
	x$row <- NULL
	d <- merge(d, x, by="hhid", all.x=TRUE)
	d$fertilizer_used <- !is.na(d$fertilizer_type)
	d$fertilizer_type[!d$fertilizer_used] <- "none"
	i <- c("fertilizer_amount", paste0(nms, "_fertilizer"))
	d[i] <- d[i] / d$field_size
	d[!d$fertilizer_used, i] <- 0

	## labour (days) and costs (INR) for the plot
	x <- data.frame(hhid = as.character(r$row), area = area)
	family <- r[, grep("(Male|Female)\\*Family labor$", names(r))]
	hired <- r[, grep("(Male|Female)\\*Hired labor$", names(r))]
	wage <- r[, grep("(Male|Female) labor wate rate$", names(r))]
	# one wage of 2000, where 200 is the normal rate
	wage[wage > 1000] <- 200
	x$plot_labour_hh <- rowSums(family, na.rm=TRUE)
	x$plot_labour_hired <- rowSums(hired, na.rm=TRUE)
	x$labour <- (x$plot_labour_hh + x$plot_labour_hired) / area
	# there are no wages for some days of hired labour; the cost is then unknown
	wage[is.na(wage) | wage == 0] <- NA
	hired[is.na(hired)] <- 0
	x$labour_cost <- rowSums(ifelse(hired == 0, 0, as.matrix(hired * wage))) / area
	x$weeding_labour <- rowSums(r[, grep("HerbiWeeding.*(Family|Hired) labor$", names(r))], na.rm=TRUE) / area
	x$fertilizer_labour <- rowSums(r[, grep("Fertilize(Male|Female).*(Family|Hired) labor$", names(r))], na.rm=TRUE) / area
	x[x$labour == 0, c("plot_labour_hh", "plot_labour_hired", "labour", "labour_cost", "weeding_labour", "fertilizer_labour")] <- NA
	x$land_prep_cost <- rowSums(r[, c("*2.3. LPInput & others cost", "*2.3. LPMachinery & transport cost")], na.rm=TRUE) / area
	x$equipment_cost <- rowSums(r[, c("*2.3. LPMachinery & transport cost", "*2.4. TPRESTBMachinery & transport cost", "*2.9. HarvestingMachinery & transport cost", "*2.10. Thre&CleMachinery & transport cost")], na.rm=TRUE) / area
	x$fertilizer_cost <- r[["*2.6. FertilizeInput & others cost"]] / area
	x$herbicide_cost <- r[["*2.5. HerbiWeedingInput & others cost"]] / area
	x$pesticide_cost <- r[["*2.8. PesticideInput & others cost"]] / area
	i <- c("*2.7. IrrigationInput & others cost", "*2.7. IrrigationMachinery & transport cost")
	x$irrigation_cost <- ifelse(rowSums(!is.na(r[, i])) == 0, NA, rowSums(r[, i], na.rm=TRUE) / area)
	i <- c("*2.2. CompostInput & others cost", "*2.2. CompostMachinery & transport cost")
	x$OM_cost <- ifelse(rowSums(!is.na(r[, i])) == 0, NA, rowSums(r[, i], na.rm=TRUE) / area)

	## pesticides
	x$herbicide_used <- r[["HerbicideDo you apply herbicide to control weed?"]] == "Yes"
	x$insecticide_used <- r[["InsecticideDo you apply insecticide to control any insect?"]] == "Yes"
	x$fungicide_used <- r[["FungicideDo you apply fungicide to control any diseases?"]] == "Yes"
	x$herbicide_times <- as.integer(ifelse(x$herbicide_used, r[["HerbicideNo. of application"]], 0))
	x$insecticide_times <- as.integer(ifelse(x$insecticide_used, r[["InsecticideNo. of application"]], 0))
	x$fungicide_times <- as.integer(ifelse(x$fungicide_used, r[["FungicideNo. of application"]], 0))
	x$herbicide_cost[!x$herbicide_used] <- 0
	x$pesticide_cost[!(x$insecticide_used | x$fungicide_used)] <- 0

	# spelling variants (start of the name, in lower case) and active ingredients
	brands <- rbind(
		data.frame(type="Herbicide", ai="butachlor", brand="^(butach|bhutach|butcha|batac)"),
		data.frame(type="Herbicide", ai="oxadiargyl", brand="^(top ?star|stop ?star)"),
		data.frame(type="Herbicide", ai="pyrazosulfuron", brand="^(sathi|saathi)"),
		data.frame(type="Herbicide", ai="bispyribac-sodium", brand="^(nomin|nomm|nonin|jomin)"),
		data.frame(type="Herbicide", ai="pretilachlor", brand="^(pitach|pitch|pitlach|petach|pretila|rifit|rift|hifit|pifit)"),
		data.frame(type="Herbicide", ai="2,4-D", brand="^(24-?d|2-4-|amine salt)"),
		data.frame(type="Herbicide", ai="pendimethalin", brand="^(pandigan|pendigaan)"),
		data.frame(type="Herbicide", ai="chlorimuron-ethyl;metsulfuron", brand="^all.mix"),
		data.frame(type="Insecticide", ai="imidacloprid", brand="^(imid|emida|pmida|confido)"),
		data.frame(type="Insecticide", ai="chlorpyrifos", brand="^(chlorp|chlorop|clorop)"),
		data.frame(type="Insecticide", ai="phorate", brand="^(phorate|forat|thimet|trimet)"),
		data.frame(type="Insecticide", ai="carbofuran", brand="^(furadon|forad|forod)"),
		data.frame(type="Insecticide", ai="fipronil", brand="^(regent|rogent)"),
		data.frame(type="Insecticide", ai="chlorantraniliprole", brand="^fertar|^ferter"),
		data.frame(type="Insecticide", ai="triazophos", brand="^(trejoph|trajoph|trijoph|triloph|trigoph)"),
		data.frame(type="Insecticide", ai="cypermethrin", brand="^(cybermed|supermor|super mothin)"),
		data.frame(type="Fungicide", ai="hexaconazole", brand="^(conta|canta|kanta|konta|hexacon)"),
		data.frame(type="Fungicide", ai="carbendazim", brand="^(carb|carned|bab|bavis)"),
		data.frame(type="Fungicide", ai="edifenphos", brand="^(hinosan|henosen|ediphen)"),
		data.frame(type="Fungicide", ai="tricyclazole", brand="^tricyc")
	)
	for (type in c("Herbicide", "Insecticide", "Fungicide")) {
		b <- brands[brands$type == type, ]
		p <- sapply(c("a", "b", "c"), \(i) {
			nm <- tolower(r[[paste0(type, i, ". Product name")]])
			out <- ifelse(is.na(nm), NA, "unknown")
			for (j in 1:nrow(b)) out[grepl(b$brand[j], nm)] <- b$ai[j]
			out
		})
		p <- apply(p, 1, \(i) paste(sort(unique(stats::na.omit(i))), collapse=";"))
		used <- x[[paste0(tolower(type), "_used")]]
		x[[paste0(tolower(type), "_product")]] <- ifelse(!used, "none", ifelse(p == "", "unknown", p))
	}
	x$area <- NULL
	d <- merge(d, x, by="hhid")

	## locations. Spelling variants, the name used, and the centroid of the village in https://github.com/datta07/INDIAN-SHAPEFILES
	# uncertainty is larger for centroids of a gram panchayat (3000-4000), the town of Nimapada, or a block (Phulapal)
	spelling <- c(Uchapur="Uchhupur", Uchupur="Uchhupur", Odatoraboi="Odataraboi", Odataroboi="Odataraboi", ojokanadua="Jokanadua",
		Badabingura="Gadabhingura", Gadabingura="Gadabhingura", Chatola="Chatol", Beharda="Beherada", Gaindal="Gaindol", Kundiha="Kundisa", Kundisha="Kundisa",
		Chitera="Chitra", Taradapada="Tarapada", Analpur="Analapur", Lambilo="Lombilo", Lambilu="Lombilo", Samarikilo="Sanarikilo", Sanarokilo="Sanarikilo",
		Chhenau="Chhenua", Chenua="Chhenua", Nakodeho="Nakadiha", Odokhando="Odakhandi", Tarabaisasan="Tarabhaisasan", tarabhaisasan="Tarabhaisasan",
		Toroboisasan="Tarabhaisasan", Bhunti="Bhanti", Arakal="Orakal", "Bara Gada"="Baragada", Odangapada="Adangapada", Lohapada="Lohapur", Lohopur="Lohapur",
		Phulapalpatue="Phulapal", Phullapalo="Phulapal", Phullopalo="Phulapal", Chunadiha="Chunudiha", Chunadina="Chunudiha", Dangua="Dangura", Darunga="Dangura",
		Chakarapada="Chakrapada")
	i <- d$location %in% names(spelling)
	d$location[i] <- spelling[d$location[i]]
	# Mangarajpur is the name of a village in Pipili block and of a village in Nimapada block
	i <- as.character(r$row[r$Village %in% "Mangarajpur" & r$Block == "Nimapada"])
	d$location[d$hhid %in% i] <- "Mangarajpur (Nimapada)"

	geo <- data.frame(matrix(byrow=TRUE, ncol=4, c(
		"Odataraboi", 85.7757, 20.0490, 1500,
		"Pidhapatna", 85.7809, 20.0260, 1500,
		"Jokanadua", 85.7809, 20.0366, 1500,
		"Rench", 85.7731, 20.0357, 1500,
		"Renga", 85.7810, 20.0370, 4000,
		"Humara", 85.7684, 20.0226, 1500,
		"Jenapur", 85.7850, 20.0000, 2500,
		"Jaypur", 85.7707, 20.0866, 3000,
		"Ankoi", 85.7355, 20.0879, 1500,
		"Gadabhingura", 85.9299, 19.8915, 1500,
		"Chatol", 85.9614, 19.8895, 1500,
		"Beherada", 85.9701, 19.8918, 1500,
		"Inchol", 85.9839, 19.9006, 1500,
		"Bairipur", 85.9785, 19.9080, 1500,
		"Gaindol", 85.9398, 19.8586, 1500,
		"Talakapa", 85.9667, 19.9109, 1500,
		"Uchhupur", 85.9726, 19.9196, 1500,
		"Bedapur", 86.0319, 19.9462, 1500,
		"Basantadiha", 85.9960, 19.9180, 3000,
		"Kundisa", 86.0673, 19.9461, 1500,
		"Chitra", 86.0866, 19.9611, 1500,
		"Madhupada", 86.0780, 19.9480, 4000,
		"Mandupada", 86.0780, 19.9480, 4000,
		"Bamara", 86.1364, 19.8891, 1500,
		"Antuar", 85.9660, 20.0335, 1500,
		"Tarapada", 85.9767, 20.0402, 1500,
		"Analapur", 86.0440, 20.0391, 1500,
		"Bhogosalada", 86.0447, 20.0334, 1500,
		"Lombilo", 85.9545, 20.0650, 1500,
		"Sanarikilo", 86.0346, 20.0369, 1500,
		"Chhenua", 86.0087, 20.1026, 1500,
		"Nakadiha", 86.0052, 20.0947, 3000,
		"Dhaleswar", 85.9630, 20.0562, 1500,
		"Odakhandi", 85.9625, 20.0679, 1500,
		"Resinga", 85.9165, 20.0494, 1500,
		"Sanasiruvilla", 85.9213, 20.0250, 1500,
		"Tarabhaisasan", 85.9043, 20.0500, 1500,
		"Kasiasasan", 85.9169, 20.0357, 1500,
		"Patapur", 85.9906, 20.0513, 4000,
		"Kiakanta", 85.9906, 20.0513, 4000,
		"Durgapur", 85.9101, 20.0607, 1500,
		"Kuanrpur", 85.9108, 20.0809, 1500,
		"Mangarajpur (Nimapada)", 85.9040, 20.0650, 3000,
		"Bhanti", 85.9781, 20.0288, 1500,
		"Orakal", 85.8261, 20.1382, 1500,
		"Dhanpur", 85.8293, 20.1222, 1500,
		"Samalapur", 85.8314, 20.1286, 1500,
		"Bahabaja", 85.8290, 20.0860, 3000,
		"Sasthasa", 85.8290, 20.0860, 3000,
		"Baragada", 85.8362, 20.0625, 1500,
		"Dahangiria", 85.8078, 20.0662, 1500,
		"Kulasekharpatna", 85.8221, 20.0672, 1500,
		"Mangarajpur", 85.8196, 20.0732, 1500,
		"Adangapada", 85.8629, 20.1330, 1500,
		"Lohapur", 85.8730, 20.1305, 1500,
		"Gangapada", 85.8821, 20.1317, 1500,
		"Srikanthapur", 85.8559, 20.0973, 1500,
		"Madhupur", 85.8782, 20.1824, 1500,
		"Phulapal", 85.8337, 20.0776, 17000,
		"Chunudiha", 85.9310, 19.9250, 4000,
		"Dangura", 85.9130, 19.9464, 1500,
		"Chakrapada", 85.8906, 19.9534, 1500,
		"Otarakera", 85.7921, 19.9746, 1500
	)))
	names(geo) <- c("location", "longitude", "latitude", "geo_uncertainty")
	geo[2:4] <- lapply(geo[2:4], as.numeric)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$geo_source <- "https://github.com/datta07/INDIAN-SHAPEFILES"
	# village not reported; centroid of the district
	i <- is.na(d$location)
	d$longitude[i] <- 85.83
	d$latitude[i] <- 19.92
	d$geo_uncertainty[i] <- 50000

	d$country <- "India"
	d$adm1 <- "Odisha"
	d$adm2 <- "Puri"
	d$geo_from_source <- FALSE
	d$season <- "kharif"
	d$survey_year <- 2016L
	d$currency <- "INR"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
