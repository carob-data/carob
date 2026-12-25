# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# yield_estimated: yield that was expected before the harvest (kg/ha, fresh tubers)
# yield_first, yield_second, yield_third: yield of the tuber size classes; yield is their sum (kg/ha)
# yield_vs_previous_year: yield compared with that of the previous year (higher, same, lower)
# percentage_consumed: percentage of the harvest used for home consumption (%)
# percentage_seed: percentage of the harvest kept as seed (%)
# harvest_end_date: last day of the harvest
# residue_left: percentage of the crop residue left on the field after harvest (%)
# planting_labour: labour used for planting (person-days/ha, 8 hours per day)
# wage: cost of one day of work at planting (currency/day)
# seed_age: number of years that the farmer has kept or used the seed (years)
# second_crop: second crop that the farmer registered for the same campaign
# farmer_group_member: is the farmer a member of a farmer organization?
# In long:
# pest_damage: crop damaged by the pest (%)
# weather_damage: crop damaged by the weather (%)
# nutrient_damage: crop damaged by nutrient deficiencies (%)
# weed_type: broadleaf and/or narrowleaf weeds
# pest_control: type of pest and disease control (chemical, biological, physical)
# crop_condition: general condition of the plot (good, fair, poor)

## NEW VALUES
# planting_implement: spade, pick, animal plough
# planting_method: animal (planted in furrows made with oxen)
# disease: botrytis, soft rot, seed tuber rot, unknown
# pest_species: horse, Diabrotica
# crop: oca (in long); mashua and ulluco (in second_crop)
# stress: establishment

carob_script <- function(path) {

"
Agronomic log of small potato farmers during the 2021-2022 campaign in the districts of Chugay, Pataz, Pías y Tayabamba in the department of La Libertad - Peru.

This dataset corresponds to the records of small potato farmers carried out during the 2021-2022 campaign in the districts of Chugay, Pataz, Pías, and Tayabamba, in the department of La Libertad - Peru. Corresponding to the different activities in their agricultural plots, such as field preparation, planting, agronomic management, pest and disease management, and harvest. This dataset has been developed considering the e-Agrology platform and using the modules: Farmers-crops-site (n=759), sowing (n=684), visit (n=794), harvest (n=592), productivity (n=592), and soil analysis (n=204).
"

issues <- "
	131 harvests of 2021 have no earlier sowing and are unrelated to plot area (previous campaign?); yield is NA.
	Is the variety 'Peruana' the same as 'Peruanita'? Both names are kept.
	Is it correct that a Site code is one farm? No other farmer code is given.
"

notes <- "
	A record is one potato crop on one farm (hhid = Site). Records of the sheets were linked by Site and date.
	real_yield is used as t per plot, although the dictionary has t/ha.
	Harvest increases with planted area; harvest / area has a median of 12.5 t/ha for all plot sizes.
	yield is the sum of the size classes, divided by the planted area (registered plot area if not sown).
	A harvest was linked to the sowing at the same Site 80 to 335 days earlier.
	Harvests and products without a common key were paired by Site and order of entry.
	Two products records without Site (ID 441, 485) got it from the order of the harvest sheet.
	yield is NA above 55 t/ha or below 1 t/ha, and for CH-30, CH-237, CH-377 (two sowings, one harvest).
	Variety and seed are only given for the sowing that best matches the registered area.
	Planting date of CH-588 changed from 2021-01-12 to 2022-01-12 (harvested in September 2022).
	Seed is in kg per plot. In Pataz it was used as kg/ha if the rate was otherwise above 4000.
	seed_rate is NA outside 300 to 4000 kg/ha.
	Embrosada is a mixture of ancestral varieties. Fallow is previous crop 'none'.
	Site codes used for two farms: the second one has '-b' in hhid. CH-650, CH-651 were registered twice.
	Farms without Site have hhid 'reg-' and their register number.
	CH-620 and CH-621 are not in the register; they have the centroid of Chugay.
	The coordinates have three decimals.
	long has the visits, linked by hhid. Use the dates to link them to a crop.
	Two visits to fallow land were removed.
	severity: percentage of foliage affected; incidence and damage: percentage of the crop.
	MISSING
	Fertilizer amounts and soil sampling dates are not in the data.
	NOT PROCESSED
	Sheets 2, 3, 4 and 5: records without Site (120 sowings, 108 visits, 37 harvests, 38 products).
	Harvests (t per plot) without a known area, including all with classes extra and discard.
	Soil: second samples '(P)', CH-565, two without Site, and CH-195 and CH-279 with two different samples.
	Soil OC: it is higher than organic matter in most samples, so not organic carbon.
	Harvest labour (4.2): it is unclear if jornales are per person or in total.
	animal-cost: S/. per ha in the dictionary, but it looks like a price per day.
	cost_transport_seed: unclear if it is per plot.
	Reasons for choices, technologies, recommendations, phone use, and causes of yield differences.
"

	uri <- "doi:10.21223/7PDQEB"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP;PATAZ",
		publication = NA,
		project = "Excellence in Agronomy",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "01_Data-Agronomic-La Libertad-2021-2022-Farmers-Crop-Site.xlsx"]
	f2 <- ff[basename(ff) == "02_Data-Agronomic-La Libertad-2021-2022-Sowing.xlsx"]
	f3 <- ff[basename(ff) == "03_Data-Agronomic-La Libertad-2021-2022-Visit.xlsx"]
	f4 <- ff[basename(ff) == "04_Data-Agronomic-La Libertad-2021-2022-Harvest.xlsx"]
	f4a <- ff[basename(ff) == "04.1_Data-Agronomic-La Libertad-2021-2022-Crop.xlsx"]
	f5 <- ff[basename(ff) == "05_Data-Agronomic-La Libertad-2021-2022-Productivity.xlsx"]
	f5a <- ff[basename(ff) == "05.1_Data-Agronomic-La Libertad-2021-2022-Products.xlsx"]
	f6 <- ff[basename(ff) == "06_Data-Agronomic-La Libertad-2021-2022-Soil analysis.xlsx"]

	nas <- c("", "NA")
	# farmers, sowing, visits, harvest, harvest dates, productivity, products, soil
	r1 <- carobiner::read.excel(f1, na=nas)
	r2 <- carobiner::read.excel(f2, na=nas)
	r3 <- carobiner::read.excel(f3, na=nas)
	r4 <- carobiner::read.excel(f4, na=nas)
	r4a <- carobiner::read.excel(f4a, na=nas)
	r5 <- carobiner::read.excel(f5, na=nas)
	r5a <- carobiner::read.excel(f5a, na=nas)
	r6 <- carobiner::read.excel(f6, na=nas)

	crops <- c(papa="potato", embrosada="potato", "común"="potato", amarilis="potato", "huevo de indio"="potato",
		cebada="barley", avena="oats", haba="faba bean", chocho="tarwi", tarwi="tarwi", arveja="pea", oca="oca",
		mashua="mashua", olluco="ulluco", "maíz"="maize", maiz="maize", trigo="wheat", repollo="cabbage",
		lenteja="lentil", pasturas="pasture", barbecho="none", descanso="none", "en descanso"="none",
		"terreno en descanso"="none", "parcela en descanso"="none", "terreno vírgen"="none", terreno_virgen="none")

### registered farms
	varieties <- c(bretana="Bretaña", huevo_de_indio="Huevo de Indio", "huevo de indio"="Huevo de Indio", "raíz de palo"="Raíz de palo", embosada="Embrosada", "papas nativas"="mixture")
	v <- tolower(trimws(r1$variety_name))
	education <- c(sin_estudios="none", primaria_trunca="primary incomplete", primaria="primary",
		secundaria_trunca="secondary incomplete", secundaria="secondary", medio_superior_trunco="upper secondary incomplete",
		medio_superior="upper secondary", licenciatura="university")

	d1 <- data.frame(
		ID = r1$ID,
		hhid = r1$Site,
		adm2 = ifelse(tolower(r1$province) == "pataz", "Pataz", "Sánchez Carrión"),
		adm3 = c(chugay="Chugay", pataz="Pataz", pias="Pias", tayabamba="Tayabamba")[tolower(r1$district)],
		location = carobiner::fix_name(gsub("_", " ", trimws(r1$locality)), "title"),
		latitude = r1$latitude,
		longitude = r1$longitude,
		elevation = r1$elevation,
		education = education[gsub(" ", "_", trimws(tolower(r1$level_education)))],
		farming_experience = r1$experience,
		farmer_group_member = !(tolower(r1$organization) %in% c("no esta afiliado a ninguna organizacion", "ninguna", "ninguno", "independiente")),
		land_ownedby = c("comunal-asociacion"="community or association", privada="private")[r1$type_property],
		land_tenure = c(propia="owned", "Al partir"="sharecropped", "A la cuarta"="sharecropped", "A la media"="sharecropped",
			prestada="borrowed", rentada_alquilada="rented")[r1$possesion_land],
		irrigated = tolower(r1$water_regime) == "riego",
		season = c(campana_grande="major", campana_chica="minor")[tolower(r1$cycle)],
		variety = ifelse(v %in% names(varieties), varieties[v], carobiner::fix_name(v, "title")),
		variety_type = ifelse(tolower(r1$seed_type) == "mejorada", "improved", "landrace"),
		second_crop = crops[tolower(r1$crop2)],
		plot_area = as.numeric(r1$plot_area),
		seed_amount = r1$seed_adquired,
		seed_price = r1$seed_cost,
		seed_source = c(propia="own", certificada="certified", no_certificada="not certified", mercado="market")[tolower(r1$seed_category)],
		seed_age = r1$year_seed
	)
	d1$farmer_group_member[is.na(r1$organization)] <- NA
	# two farms in Tayabamba (by code and coordinates) are listed under Pataz, and for one the district is missing
	d1$adm3[grepl("^TA", d1$hhid)] <- "Tayabamba"
	# natural pasture; and first entries of the two farms that were registered twice
	d1 <- d1[!(d1$ID %in% c(678, 592, 593)), ]
	# other farms with a code that was already used
	i <- d1$ID %in% c(687, 740, 743)
	d1$hhid[i] <- paste0(d1$hhid[i], "-b")
	i <- is.na(d1$hhid)
	d1$hhid[i] <- paste0("reg-", d1$ID[i])

### sowing
	implements <- c(lampilla="hoe", lampa="hoe", "picota, lampilla"="pick;hoe", pala="spade", "pala, yunta"="spade", picota="pick",
		arado="animal plough", otro="unknown")
	# there is one value of "8/"
	d2 <- data.frame(
		sow = r2$ID,
		hhid = r2$Site,
		planting_date = as.character(as.Date(r2$planting_date)),
		planted_area = as.numeric(r2$planting_area),
		previous_crop = crops[tolower(trimws(r2$crop_before_planting))],
		planting_method = c("manual, animal"="manual;animal", "animal, manual"="manual;animal", manual="manual",
			animal="animal", motorizado="mechanized")[r2$planting_method],
		planting_implement = implements[tolower(r2$used_manual_implement)],
		row_spacing = r2$distance_furrow,
		plant_spacing = r2$distance_plants,
		seed_density = r2$planting_density,
		hired_labour = r2$how_planting == "por_jornales",
		wage = r2$manual_jornal_cost_day,
		people = r2$manual_number_people,
		hours = r2$manual_duration_jornal_day
	)
	d2$planting_date[d2$sow == 556] <- "2022-01-12"
	# impossible number of working hours per day
	d2$hours[d2$hours > 12] <- NA
	# the number of people increases with area, so it is per plot (not per ha as in the dictionary)
	d2$planting_labour <- d2$people * d2$hours / 8 / d2$planted_area
	d2 <- d2[!is.na(d2$hhid), ]

### harvest
	d4a <- data.frame(
		key = gsub("/.*", "", r4a$parent_key1),
		harvest_date = as.character(as.Date(r4a$harvest_start_date)),
		harvest_end_date = as.character(as.Date(r4a$harvest_end_date))
	)
	# a few harvests have a second (copied or empty) record
	d4a <- d4a[!is.na(d4a$key) & !duplicated(d4a$key), ]
	# one harvest ends before it starts
	d4a$harvest_end_date[which(d4a$harvest_end_date < d4a$harvest_date)] <- NA

	d4 <- data.frame(
		harv = r4$ID,
		hhid = r4$Site,
		key = r4[["meta-instance"]],
		harvest_method = c(manual="manual", ambas="manual;mechanized")[r4$harvest_method],
		residue_left = r4$percentage_stubble_plot
	)
	d4 <- merge(d4, d4a, by="key", all.x=TRUE)
	d4$key <- NULL
	d4 <- d4[!is.na(d4$hhid), ]
	d4 <- d4[order(d4$harv), ]
	d4$nr <- stats::ave(d4$harv, d4$hhid, FUN=seq_along)

### products
	p <- data.frame(
		key = r5a$parent_key3,
		class = c(extra="extra", primera="first", segunda="second", tercera="third", descarte="discard")[r5a$product_obtained],
		harvest = r5a$real_yield,
		estimated = r5a$estimated_yield,
		sold = r5a$percentage_for_sale,
		consumed = r5a[["percentage_to_self-consumption"]],
		seed = r5a$percentage_to_seed,
		price = as.numeric(gsub(",", ".", r5a$sale_price))
	)
	# one set of four products is included twice, and some records are empty
	p <- p[!duplicated(p$key) & !is.na(p$harvest), ]
	p$key <- gsub("/.*", "", p$key)
	# a price of zero means that it was not sold
	p$price[which(p$price == 0)] <- NA
	# typing error, 0.78 t was expected
	p$harvest[p$harvest == 78] <- 0.78
	# the percentages do not sum to 100
	i <- which(!((p$sold + p$consumed + p$seed) %in% 99:100))
	p[i, c("sold", "consumed", "seed")] <- NA
	p$sold <- p$sold * p$harvest
	p$consumed <- p$consumed * p$harvest
	p$seed <- p$seed * p$harvest
	p$value <- p$price * p$harvest
	p$priced <- ifelse(is.na(p$price), NA, p$harvest)

	d5a <- stats::aggregate(p[c("harvest", "estimated", "sold", "consumed", "seed")], p["key"], sum)
	d5a$percentage_sold <- d5a$sold / d5a$harvest
	d5a$percentage_consumed <- d5a$consumed / d5a$harvest
	d5a$percentage_seed <- d5a$seed / d5a$harvest
	d5b <- stats::aggregate(p[c("value", "priced")], p["key"], sum, na.rm=TRUE)
	# average price of the classes, weighted by the amounts
	d5b$crop_price <- ifelse(d5b$priced > 0, d5b$value / d5b$priced, NA)
	d5c <- stats::aggregate(p["harvest"], p[c("key", "class")], sum)
	d5c <- stats::reshape(d5c, direction="wide", idvar="key", timevar="class", sep="_")

	d5 <- data.frame(
		prod = r5$ID,
		hhid = r5$Site,
		key = r5[["meta-instance"]],
		yield_vs_previous_year = c(mayor="higher", igual="same", menor="lower")[r5$previous_year_yield]
	)
	# the order is the same as in the harvest sheet
	d5$hhid[d5$prod == 441] <- "CH-70"
	d5$hhid[d5$prod == 485] <- "CH-271"
	# the products of CH-172 are included again for CH-41
	d5$key[d5$prod == 12] <- NA
	d5 <- merge(d5, d5a[c("key", "harvest", "estimated", "percentage_sold", "percentage_consumed", "percentage_seed")], by="key", all.x=TRUE)
	d5 <- merge(d5, d5b[c("key", "crop_price")], by="key", all.x=TRUE)
	d5 <- merge(d5, d5c, by="key", all.x=TRUE)
	d5$key <- NULL
	d5 <- d5[!is.na(d5$hhid), ]
	d5 <- d5[order(d5$prod), ]
	d5$nr <- stats::ave(d5$prod, d5$hhid, FUN=seq_along)
	d5$prod <- NULL
	d4 <- merge(d4, d5, by=c("hhid", "nr"), all.x=TRUE)
	d4$nr <- NULL

### link harvest to sowing: the pair with the most normal crop duration (median 215 days)
	m <- merge(d2[c("hhid", "sow", "planting_date")], d4[c("hhid", "harv", "harvest_date")], by="hhid")
	m$days <- as.numeric(as.Date(m$harvest_date) - as.Date(m$planting_date))
	m <- m[which(m$days >= 80 & m$days <= 335), ]
	m <- m[order(abs(m$days - 215)), ]
	m <- m[!duplicated(m$sow), ]
	m <- m[!duplicated(m$harv), ]
	d4 <- merge(d4, m[c("harv", "sow")], by="harv", all.x=TRUE)

### link the registered crop to the sowing with the most similar area, but not to the next campaign (from June 2022)
	m <- merge(d1[c("hhid", "plot_area")], d2[c("hhid", "sow", "planting_date", "planted_area")], by="hhid")
	m <- m[order(m$planting_date > "2022-05-31", abs(m$plot_area - m$planted_area), m$planting_date), ]
	m <- m[!duplicated(m$hhid), ]
	d1 <- merge(d1, m[c("hhid", "sow")], by="hhid", all.x=TRUE)

	# "rec" identifies the crop
	d2$rec <- paste0("s", d2$sow)
	d1$rec <- ifelse(is.na(d1$sow), paste0("r", d1$hhid), paste0("s", d1$sow))
	d4$rec <- ifelse(is.na(d4$sow), paste0("h", d4$harv), paste0("s", d4$sow))
	# harvests of the main campaign for which there is no sowing record
	i <- which(is.na(d4$sow) & d4$harvest_date > "2021-11-30" & !(d4$hhid %in% d2$hhid) & d4$hhid %in% d1$hhid)
	d4$rec[i] <- paste0("r", d4$hhid[i])

	hhvars <- c("hhid", "adm2", "adm3", "location", "latitude", "longitude", "elevation", "education", "farming_experience",
		"farmer_group_member", "land_ownedby", "land_tenure", "irrigated")
	cropvars <- c("hhid", "rec", "season", "variety", "variety_type", "second_crop", "plot_area", "seed_amount", "seed_price", "seed_source", "seed_age")

	d2$sow <- d4$sow <- d4$harv <- NULL
	d <- merge(d1[cropvars], d2, by=c("hhid", "rec"), all=TRUE)
	d <- merge(d, d4, by=c("hhid", "rec"), all=TRUE)
	d <- merge(d, d1[hhvars], by="hhid", all.x=TRUE)

### soil
	d6 <- data.frame(
		hhid = r6$Site,
		soil_pH = r6$pH,
		soil_EC = r6$EC,
		# from % to g/kg
		soil_CaCO3 = r6$CaCo3 * 10,
		soil_SOM = r6$OM,
		soil_P = r6$P,
		soil_K = r6$K,
		soil_sand = r6$Sand,
		soil_silt = r6$Silt,
		soil_clay = r6$Clay,
		soil_texture = c(Ar.="clay", Fr.="loam", Fr.A.="sandy loam", Fr.Ar.="clay loam", Fr.Ar.A.="sandy clay loam", Fr.L.="silty loam")[r6$TC],
		soil_CEC = r6$CEC,
		soil_Ca_exch = r6[["Ca+2"]],
		soil_Mg_exch = r6[["Mg+2"]],
		soil_K_exch = r6[["K+"]],
		soil_Na_exch = r6[["Na+"]],
		soil_ex_acidity = r6[["Al+3H+"]],
		soil_ECEC = r6$Scat,
		soil_exch_bases = r6$Sbas,
		soil_BS = r6$Bsat,
		soil_bd = r6$BD
	)
	d6 <- d6[!is.na(d6$hhid) & !(d6$hhid %in% c("CH-195", "CH-279")), ]
	d <- merge(d, d6, by="hhid", all.x=TRUE)

### area and yield
	d$field_size <- ifelse(is.na(d$planted_area), d$plot_area, d$planted_area)
	# harvest is in t per plot
	d$yield <- 1000 * d$harvest / d$field_size
	d$yield[which(d$yield > 55000 | d$yield < 1000)] <- NA
	# two sowings but only one harvest
	d$yield[d$hhid %in% c("CH-30", "CH-237", "CH-377")] <- NA
	area <- ifelse(is.na(d$yield), NA, d$field_size)
	d$yield_estimated <- 1000 * d$estimated / area
	d$yield_first <- 1000 * d$harvest_first / area
	d$yield_second <- 1000 * d$harvest_second / area
	d$yield_third <- 1000 * d$harvest_third / area

	d$seed_rate <- d$seed_amount / d$plot_area
	i <- which(d$adm2 == "Pataz" & d$seed_rate > 4000)
	d$seed_rate[i] <- d$seed_amount[i]
	d$seed_rate[which(d$seed_rate < 300 | d$seed_rate > 4000)] <- NA

	d[c("rec", "planted_area", "plot_area", "seed_amount", "people", "hours", "harvest", "estimated", "harvest_extra", "harvest_first",
		"harvest_second", "harvest_third", "harvest_discard")] <- NULL

	d$geo_from_source <- TRUE
	d$geo_source <- NA
	d$geo_uncertainty <- 100
	i <- d$hhid %in% c("CH-620", "CH-621")
	d$adm2[i] <- "Sánchez Carrión"
	d$adm3[i] <- "Chugay"
	d$longitude[i] <- -77.8022
	d$latitude[i] <- -7.8205
	d$geo_from_source[i] <- FALSE
	d$geo_source[i] <- "https://github.com/juaneladio/peru-geojson"
	d$geo_uncertainty[i] <- 11300

	d$record_id <- 1:nrow(d)
	# a trial is a farm
	d$trial_id <- d$hhid
	d$country <- "Peru"
	d$adm1 <- "La Libertad"
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$currency <- "PEN"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

### visits
	stages <- c(crecimiento_yemas_raiz="sprout and root growth", emergencia_planta="emergence", desarrollo_vegetativo="vegetative",
		inicio_tuberizacion="tuber initiation", TIO="tuber initiation", tuberizacion_tuberculos="tuber bulking",
		"Cultivo en formación de tubérculos"="tuber bulking", madurez_fisiologica="maturity")
	pests <- c(pulgilla="flea beetle", gorgojo_andes="Andean potato weevil", "Gorgojo de los andes"="Andean potato weevil", trips="thrips",
		polilla_papa="potato tuber moth", "Mosca minadora"="leafminer", Gusano="caterpillar", Diabrotica="Diabrotica",
		"Aves silvestres"="birds", "Comido por caballo"="horse", "Agrotis Ypsilon"="cutworm", Prosopis="unknown")
	diseases <- c(rancha="potato late blight", Alternariosis="early blight", Alternaria="early blight", "Alternaria en papa"="early blight",
		"Alternaria solani"="early blight", "Alternaria solani en papa"="early blight", Botrytis="botrytis", Antracnosis="anthracnose",
		Roya="rust", Erwinia="black leg", "Erwinia en papa"="black leg", "Planta de papa por ataque de Erwinia"="black leg",
		"Pudricion blanda"="soft rot", "Pudrición blanda"="soft rot", "Pudrición en tubérculo semilla"="seed tuber rot",
		Rhizoctonia="black scurf", "Virus Y de la papa"="potato virus Y", otra="unknown")

	dlong <- data.frame(
		hhid = r3$Site,
		date = as.character(as.Date(r3$visit_date)),
		crop = crops[tolower(trimws(r3$crop_name))],
		growth_stage = stages[r3$crop_stage],
		pest_species = pests[r3$name_pest],
		disease = diseases[r3$name_pest],
		biocide_used = grepl("quimico", r3$ipm_type),
		pest_control = c(quimico="chemical", biologico="biological", biologico_quimico="biological;chemical", fisico="physical")[r3$ipm_type],
		weed_type = c(ambas="broadleaf;narrowleaf", hoja_ancha="broadleaf", hoja_angosta="narrowleaf")[r3$weeds_type],
		weed_severity = as.character(r3$percentage_damage_weeds),
		weeding_method = c("mecanico-manual"="manual", no_controla="none", control_quimico="herbicide",
			"mecanico_animal-maquinaria"="mechanical")[r3$how_control_weeds],
		weather_damage = r3$percentage_damage_weather,
		nutrient_damage = as.numeric(r3$percentage_damage_nutritional),
		OM_used = r3$type_fertilization %in% c("abonos_organicos", "ambos"),
		fertilizer_used = r3$type_fertilization %in% c("fertilizantes_sinteticos", "ambos"),
		crop_condition = c(bueno="good", regular="fair", malo="poor")[r3$general_condition_plot]
	)
	dlong$biocide_used[is.na(r3$ipm_type)] <- NA
	i <- is.na(r3$type_fertilization)
	dlong$OM_used[i] <- NA
	dlong$fertilizer_used[i] <- NA
	i <- !is.na(dlong$pest_species)
	dlong$pest_severity <- ifelse(i, as.character(r3$severity), NA)
	dlong$pest_damage <- ifelse(i, r3$incidence, NA)
	i <- !is.na(dlong$disease)
	dlong$disease_severity <- ifelse(i, as.character(r3$severity), NA)
	dlong$disease_incidence <- ifelse(i, as.character(r3$incidence), NA)
	dlong$severity_scale <- ifelse(is.na(dlong$pest_severity) & is.na(dlong$disease_severity) & is.na(dlong$weed_severity), NA, "0-100%")

	# combine the problems observed, the weather and the nutrient deficiencies
	s <- paste(r3$current_problem_crop, r3$weather_conditions, r3$problem_nutritional_deficiencies)
	stresses <- data.frame(
		raw = c("ninguna", "malezas", "establecimiento", "estres_hidrico|sequia", "helada", "granizada", "vientos",
			"inundacion|desborde_rios", "exceso_humedad", "deficiencias_nutricionales", "deficiencias_nitrogeno", "deficiencia_fosforo", "deficiencias_potasio"),
		stress = c("none", "weeds", "establishment", "drought", "frost", "hail", "wind", "flood", "excess water", "nutrient deficiency",
			"nitrogen deficiency", "phosphorus deficiency", "potassium deficiency")
	)
	x <- matrix("", length(s), nrow(stresses))
	for (i in 1:nrow(stresses)) {
		x[grepl(stresses$raw[i], s), i] <- stresses$stress[i]
	}
	x <- cbind(x, ifelse(is.na(dlong$pest_species), "", "pests"), ifelse(is.na(dlong$disease), "", "disease"))
	dlong$stress <- apply(x, 1, function(i) paste(i[i != ""], collapse=";"))
	# none, but with details of a problem
	i <- grepl("^none;", dlong$stress)
	dlong$stress[i] <- gsub("^none;", "", dlong$stress[i])
	dlong$stress[dlong$stress == ""] <- NA

	dlong <- dlong[!is.na(dlong$hhid) & !is.na(dlong$crop) & dlong$crop != "none", ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
