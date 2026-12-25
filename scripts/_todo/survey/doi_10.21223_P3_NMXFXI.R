# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: ulluco (Ullucus tuberosus), oca (Oxalis tuberosa), mashua (Tropaeolum tuberosum), maca (Lepidium meyenii)
# fertilizer_type: phosphate, potash (type known, product not known)
# OM_type: sheep manure, guinea pig manure
# insecticide_product: methamidophos; fungicide_product: propineb, benalaxyl, fentin acetate
# animal: alpaca, llama

carob_script <- function(path) {

"
Innovaciones Tecnológicas y Mercados Diferenciados para Productores de Papa Nativa.

El proyecto tuvo como objetivo general 'Mejorar la calidad de vida de pequeños productores de papas nativas de la región andina, a través de la incorporación de innovaciones tecnológicas a sus sistemas productivos y el acceso a mercados diferenciados, para aprovechar la biodiversidad de papas nativas'. El proyecto se constituyó en una plataforma para validar y enriquecer las experiencias exitosas alrededor del cultivo de papas nativas, centrándose en los temas: caracterización de la biodiversidad, generación de innovaciones tecnológicas de producción y post cosecha, incorporación de las papas nativas en cadenas de valor, fortalecimiento de los productores en producción y gestión empresarial, difusión de la biodiversidad y gastronomía andina a través de campañas publicitarias dirigidas a revalorizar las papas nativas. Las encuestas fueron 170 y se realizaron en julio del 2007 en el caso de Perú. Las comunidades beneficiarias fueron: San Cristóbal de Ñahuín, Vista Alegre, Mullaca, San José de Aymara y Pazos en el Distrito de Pazos, Provincia de Tayacaja en la Región Huancavelica; y en las Comunidades de Marcavalle, Patalá, 2 de Mayo y Libertadores en el Distrito de Pucará, Provincia de Huancayo en la Región Junín.
"

issues <- "
	The unit of the fertilizer amounts is not clear (kg, or 50 kg bags); amounts, N, P and K are NA.
	The growing season is not given ('last campaign'); 2006-2007 is assumed because of the interview dates.
	Farm areas of 50, 80 and 175 ha (households 62, 60 and 59) may include communal land.
"

notes <- "
	A record is a potato variety, or another crop, of a household. The 170 households are all in Peru.
	Coordinates are the center of the district; the columns for GPS coordinates and elevation are empty.
	seed_rate is NA if the potato seed rate is < 50 or > 10,000 kg/ha (14 records); the area must be wrong.
	Limits for the seed rate of other crops: 500 kg/ha for grains and 5000 kg/ha for tubers.
	variety 'mixture' (chaccro) is a mix of native varieties grown on one field.
	Tenure and irrigation are for the crop, not for each potato variety.
	Fertilizer, manure and pesticides are for native potato, and are repeated for all the potato varieties of a household.
	OM_amount is sacks/ha x kg per sack; NA if a sack weighs < 10 kg.
	Fertilizer 'phosphate' and 'potash' have no product name; brands (Super Mix, Molimax) are 'unknown'.
	Trade names of pesticides were translated to active ingredients; products that are not known are 'unknown'.
	insecticide_times and fungicide_times are for the product that was used most often; 2.5 was rounded up to 3.
	Pests and diseases with a local name that was not identified (Gusanera, Seca Seca, Mancha Foliar) are left out.
	A crop price of 12 per kg is NA. Prices of 2 to 3.5 are for the varieties Shiri, Mangua and Peruanita.
	credit_access is whether the household got credit in the last 12 months.
	hh_size is the number of persons listed (at most 9).
	livestock is in long, by hhid.
	MISSING: yield, because the weight of a sack of harvested potato is not known (see NOT PROCESSED).
	NOT PROCESSED
	Potato harvested and sold (sacks): the questionnaire asks for the weight of a harvest sack, but it is not in the data.
	The weight of a sack of seed is known, but a sack of harvest can be heavier (80 to 120 kg in the example form).
	Household members other than the head, and the names of people.
	Prices of fertilizer, manure and foliar fertilizer; use of the harvest for food, seed and chuno; storage.
	Land preparation (barbecho, ticpa): for all commercial or mixed varieties, often several methods.
	Lost varieties, scores of varieties, organizations, trust, division of tasks, training, household goods.
"

	uri <- "doi:10.21223/P3_NMXFXI"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP;INIA",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "seed_rate;crop_price",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 70
	)

	f <- ff[basename(ff) == "01_Encuesta Datos -Proyecto Innovaciones Tecnologicas y Mercados Diferenciados para Productores de Papa Nativas.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))

	## households. In most questions 0 is missing
	d1 <- data.frame(
		hhid = as.character(r$Codigo),
		country = "Peru",
		adm1 = c(Junin="Junín", Huancavelica="Huancavelica")[r[["1_5Departamento"]]],
		adm2 = r[["1_6Provincia"]],
		adm3 = c(Pucara="Pucará", Pazos="Pazos")[r[["1_7Distrito"]]],
		location = r[["1_8Comunidad"]],
		interview_date = substr(as.character(r[["1_3Fecha"]]), 1, 10),
		farmland = as.numeric(r[["2_1Areatotal"]]),
		grassland = as.numeric(r[["2_3Areapasto"]]),
		cropland_fallow = as.numeric(r[["2_4AreaDescanzo"]]),
		n_fields = as.integer(r[["2_2Nroparcelas"]]),
		cooperative_member = c(TRUE, FALSE)[match(r[["7_1AsocProd"]], 1:2)],
		credit_access = c(TRUE, FALSE)[match(r[["9_1Finaciamiento"]], 1:2)],
		water_source = c("piped (in the house)", "piped (outside the house)", "public tap", "well", "surface water or spring")[match(r[["8_2Agua"]], 1:5)],
		electricity = c(TRUE, FALSE, FALSE, FALSE)[match(r[["8_3Alumbrado"]], c(1, 2, 3, 5))],
		sanitation = c("sewer", "septic tank", "septic tank", "latrine", "river or canal", "none")[match(r[["8_4Servicios"]], 1:6)]
	)
	d1$farmland[which(d1$farmland == 0)] <- NA
	d1$n_fields[which(d1$n_fields == 0)] <- NA

	geo <- data.frame(
		adm3 = c("Pucará", "Pazos"),
		longitude = c(-75.1015, -75.0283),
		latitude = c(-12.1822, -12.2562),
		geo_uncertainty = c(6000, 7100),
		geo_from_source = FALSE,
		geo_source = "https://github.com/juaneladio/peru-geojson"
	)
	d1 <- merge(d1, geo, by="adm3", all.x=TRUE)

	people <- lapply(1:9, function(i) data.frame(
		hhid = as.character(r$Codigo),
		head = r[[paste0("6_1GradoParent", i)]] %in% 1,
		age = as.numeric(r[[paste0("6_1Edad", i)]]),
		sex = c("male", "female")[match(r[[paste0("6_1Sexo", i)]], 1:2)],
		education = c("none", "primary (incomplete)", "primary", "secondary (incomplete)", "secondary", "technical",
			"university (incomplete)", "university")[match(r[[paste0("6_1GradoInst", i)]], 1:8)],
		civil_status = c("married", "single", "separated", "cohabiting", "widowed")[match(r[[paste0("6_1EstadoCivil", i)]], 1:5)]
	))
	people <- do.call(rbind, people)
	people <- people[!is.na(people$age) | !is.na(people$sex), ]
	hhsize <- aggregate(list(hh_size=people$hhid), people["hhid"], length)
	d1 <- merge(d1, hhsize, by="hhid", all.x=TRUE)
	head <- people[people$head, c("hhid", "age", "sex", "education", "civil_status")]
	# the first person if there are two heads
	head <- head[!duplicated(head$hhid), ]
	d1 <- merge(d1, head, by="hhid", all.x=TRUE)

	## livestock
	animals <- c(Vacas="cattle", Toros="cattle", Caballos="horse", Burros="donkey", Ovinos="sheep", Pollos="chicken", Patos="duck",
		Alpacas="alpaca", Cerdos="pig", Llamas="llama", Cabras="goat", Cuyes="guinea pig", Conejos="rabbit")
	long <- lapply(names(animals), function(i) data.frame(
		hhid = as.character(r$Codigo),
		animal = animals[[i]],
		heads = as.numeric(r[[paste0("8_6", i)]])
	))
	long <- do.call(rbind, long)
	# cows and bulls
	long <- aggregate(heads ~ hhid + animal, long, sum)

	## crops
	d2 <- lapply(1:5, function(i) data.frame(
		hhid = as.character(r$Codigo),
		name = r[[paste0("2_5C", i, "nombre")]],
		area = as.numeric(r[[paste0("2_5C", i, "Area")]]),
		# sacks of seed
		seed_sacks = as.numeric(r[[paste0("2_5C", i, "Scacos")]]),
		kg = as.numeric(r[[paste0("2_5C", i, "Kilos")]]),
		land_tenure = c("owned", "sharecropping", "rented", "communal")[match(r[[paste0("2_5C", i, "Tenencia")]], 1:4)],
		irrigated = c(TRUE, FALSE)[match(r[[paste0("2_5C", i, "Riego")]], 1:2)]
	))
	d2 <- do.call(rbind, d2)

	# Shiri is a potato variety; it is also in the table with varieties. "Flor Ilusi(on)" is a flower.
	crops <- data.frame(
		name = c("Papa", "Olluco", "Oca", "Mashua", "Maca", "Cebada", "Haba", "Avena", "Arveja", "Linasa", "Linaza", "Quinua", "Tarwi", "Tarhui",
			"Maiz", "Trigo", "Pastos", "Rey Gras"),
		crop = c("potato", "ulluco", "oca", "mashua", "maca", "barley", "faba bean", "oats", "pea", "linseed", "linseed", "quinoa", "tarwi", "tarwi",
			"maize", "wheat", "pasture", "rye grass"),
		yield_part = c("tubers", "tubers", "tubers", "tubers", "roots", "grain", "seed", "grain", "seed", "seed", "seed", "seed", "seed", "seed",
			"grain", "grain", "aboveground biomass", "aboveground biomass"),
		max_seed = c(10000, 5000, 5000, 5000, 500, 500, 500, 500, 500, 500, 500, 500, 500, 500, 500, 500, 500, 500)
	)
	d2 <- merge(d2, crops, by="name")
	d2$seed_rate <- d2$seed_sacks * d2$kg / d2$area
	d2$seed_rate[which(d2$seed_rate == 0 | d2$seed_rate > d2$max_seed)] <- NA
	d2$field_size <- d2$area

	potato <- d2[d2$crop == "potato", ]
	other <- d2[d2$crop != "potato", c("hhid", "crop", "yield_part", "field_size", "seed_rate", "land_tenure", "irrigated")]
	# kg in a sack of potato seed
	potato$kg[which(potato$kg == 0)] <- NA

	## potato varieties
	d3 <- lapply(1:9, function(i) data.frame(
		hhid = as.character(r$Codigo),
		i = i,
		variety = as.character(r[[paste0("2_6V", i, "Nombre")]]),
		field_size = as.numeric(r[[paste0("2_6V", i, "Area")]]),
		seed_sacks = as.numeric(r[[paste0("2_6V", i, "Sacos")]]),
		harvest = as.numeric(r[[paste0("2_6V", i, "CosechaSacos")]]),
		sold = as.numeric(r[[paste0("2_6V", i, "VentaSacos")]]),
		crop_price = as.numeric(r[[paste0("2_6V", i, "Precio")]]),
		seed_source = c("purchased", "own", "exchange", "other")[match(r[[paste0("2_6V", i, "SemillaDonde")]], 1:4)],
		market_type = c("intermediary", "local market", "regional market", "supermarket", "other")[match(r[[paste0("2_6V", i, "VentaDonde")]], 1:5)]
	))
	d3 <- do.call(rbind, d3)
	d3 <- d3[!is.na(d3$variety) | !is.na(d3$field_size) | !is.na(d3$seed_sacks) | !is.na(d3$harvest), ]
	d3 <- d3[!(d3$variety %in% c("Nada", "No siembra en mezcla")), ]
	# the ninth row of the table is for the mixture
	d3$variety[d3$i == 9] <- "mixture"

	spelling <- data.frame(
		variety = c("A. Peruana", "A. Crespa", "A. Centro", "A. del Centro", "Muruhuayro", "Yanahuayro", "Huayro rojo", "Huayro Negra",
			"Santo Domigno", "Callhuar", "Yana Huari", "Huamantanga Negro", "Tomasa"),
		name = c("Amarilla Peruana", "Amarilla Crespa", "Amarilla del Centro", "Amarilla del Centro", "Muru Huayro", "Yana Huayro", "Huayro Rojo", "Huayro Negro",
			"Santo Domingo", "Callhua", "Yanahuari", "Huamantanga Negra", "Tomasa Condemayta")
	)
	i <- match(d3$variety, spelling$variety)
	d3$variety <- ifelse(is.na(i), d3$variety, spelling$name[i])
	types <- data.frame(
		variety = c("Yungay", "Andina", "Perricholi", "Canchan", "Tomasa Condemayta", "Peruanita", "Huayro", "mixture"),
		variety_type = c("improved", "improved", "improved", "improved", "improved", "landrace", "landrace", "landrace")
	)
	d3 <- merge(d3, types, by="variety", all.x=TRUE)

	d3 <- merge(d3, potato[, c("hhid", "kg", "land_tenure", "irrigated")], by="hhid", all.x=TRUE)
	d3$seed_rate <- d3$seed_sacks * d3$kg / d3$field_size
	d3$percentage_sold <- ifelse(d3$harvest > 0 & d3$sold <= d3$harvest, 100 * d3$sold / d3$harvest, NA)
	d3$crop_price[which(d3$crop_price == 0 | d3$crop_price > 10)] <- NA
	d3$currency <- ifelse(is.na(d3$crop_price), NA, "PEN")

	# the area is wrong if the seed rate is impossible
	wrong <- which(d3$seed_rate < 50 | d3$seed_rate > 10000)
	d3$seed_rate[wrong] <- NA
	d3 <- d3[, setdiff(names(d3), c("i", "seed_sacks", "harvest", "sold", "kg"))]

	d3$crop <- "potato"
	d3$yield_part <- "tubers"

	## inputs for native potato
	d4 <- data.frame(
		hhid = as.character(r$Codigo),
		OM_used = c(TRUE, FALSE)[match(r[["3_1GuanoUtiliza"]], 1:2)],
		foliar_fertilizer_used = c(TRUE, FALSE)[match(r[["3_3UtilizaAbono"]], 1:2)],
		fertilizer_used = c(TRUE, FALSE)[match(r[["3_5QuimicoUtiliza"]], 1:2)]
	)

	manure <- data.frame(
		name = c("De Corral", "De Ovino", "Gallinaza", "De Gallina", "De Pollo", "De Granja", "Organico", "De Vacuno", "De Corral y Ovino", "De Corral y Vacuno",
			"De Corral mas Pollo", "De Ovino y Cuy", "De Caballo y Cerdo", "Compost", "Cuy / Vaca"),
		type = c("farmyard manure", "sheep manure", "poultry manure", "poultry manure", "poultry manure", "unknown", "unknown", "cattle dung", "farmyard manure;sheep manure", "cattle dung;farmyard manure",
			"farmyard manure;poultry manure", "guinea pig manure;sheep manure", "farmyard manure", "compost", "cattle dung;guinea pig manure")
	)
	om <- lapply(1:2, function(i) data.frame(
		hhid = as.character(r$Codigo),
		name = r[[paste0("3_2GuanoTipo", i)]],
		kg = as.numeric(r[[paste0("3_2GuanoKilosSaco", i)]]),
		# sacks per ha
		sacks = as.numeric(r[[paste0("3_2GuanoCuantos", i)]])
	))
	om <- do.call(rbind, om)
	om <- merge(om, manure, by="name")
	om$amount <- ifelse(om$kg >= 10 & om$sacks > 0, om$kg * om$sacks, NA)
	omtype <- aggregate(list(OM_type=om$type), om["hhid"], function(i) paste(sort(unique(unlist(strsplit(i, ";")))), collapse=";"))
	omsum <- aggregate(list(OM_amount=om$amount), om["hhid"], sum)
	d4 <- merge(d4, omtype, by="hhid", all.x=TRUE)
	d4 <- merge(d4, omsum, by="hhid", all.x=TRUE)
	d4$OM_used[!is.na(d4$OM_type)] <- TRUE
	i <- which(!d4$OM_used)
	d4$OM_type[i] <- "none"
	d4$OM_amount[i] <- 0

	products <- c(UreaCantidad1="urea", PotasioCantidad1="potash", FosforoCantidad1="phosphate", NitratoCantidad1="AN", Comp2020Cant1="NPK")
	fert <- lapply(names(products), function(i) data.frame(
		hhid = as.character(r$Codigo),
		type = ifelse(as.numeric(r[[paste0("3_5", i)]]) > 0, products[[i]], NA)
	))
	brands <- c("N-P-K"="NPK", "20-20-20"="NPK", "25-25-25"="NPK", "Cloruro"="KCl", "Hormona"=NA, "Todos menos potasio"=NA)
	fert2 <- lapply(1:2, function(i) {
		x <- r[[paste0("3_5Otros", i)]]
		data.frame(
			hhid = as.character(r$Codigo),
			type = ifelse(x %in% names(brands), brands[x], ifelse(is.na(x) | x == "0", NA, "unknown"))
		)
	})
	fert <- do.call(rbind, c(fert, fert2))
	fert <- fert[!is.na(fert$type), ]
	fert <- aggregate(list(fertilizer_type=fert$type), fert["hhid"], function(i) paste(sort(unique(i)), collapse=";"))
	d4 <- merge(d4, fert, by="hhid", all.x=TRUE)
	d4$fertilizer_used[!is.na(d4$fertilizer_type)] <- TRUE
	i <- which(!d4$fertilizer_used)
	d4$fertilizer_type[i] <- "none"
	d4$fertilizer_amount <- ifelse(d4$fertilizer_type %in% "none", 0, NA)
	d4$N_fertilizer <- d4$P_fertilizer <- d4$K_fertilizer <- d4$fertilizer_amount

	## pests and diseases
	groups <- paste0(rep(1:4, each=3), c("a", "b", "c"))
	pest <- lapply(groups, function(i) data.frame(
		hhid = as.character(r$Codigo),
		name = as.character(r[[paste0("4_1Plaga", i)]]),
		product = as.character(r[[paste0("4_1Producto", i)]]),
		times = as.numeric(r[[paste0("4_1NroAplic", i)]])
	))
	dis <- lapply(groups, function(i) data.frame(
		hhid = as.character(r$Codigo),
		name = as.character(r[[paste0("4_1Enferm", i)]]),
		product = as.character(r[[paste0("4_1EnfProduc", i)]]),
		times = as.numeric(r[[paste0("4_1EnfAplic", i)]])
	))
	pest <- do.call(rbind, c(pest, dis))

	# "utush curo" and "papa curo" are the larvae of the weevil
	pests <- data.frame(
		name = c("Gorgojo", "Utushcuro", "Otushcuro", "Utshcuro", "Utush", "Papacuro", "Piqui Piqui", "Piqui Piqu", "Epitrix", "Pulgitha",
			"Polilla", "Pulgon", "Pulgones", "Trips", "Mosca Minadora", "Mosca Aminadora", "Nematodo", "Nematodos"),
		pest_species = c(rep("Andean potato weevil", 6), rep("flea beetle", 4),
			"potato tuber moth", "aphid", "aphid", "thrips", "leafminer", "leafminer", "nematode", "nematode")
	)
	diseases <- data.frame(
		name = c("Rancha", "Rancha Negra", "Phitoptora", "Rancha Fangosa", "Ranchanay", "Alternaria", "Mancha Alternaria", "Rancha Altenaria", "Rancha Alternaria", "Rizocta"),
		disease = c(rep("potato late blight", 5), rep("early blight", 2), rep("early blight;potato late blight", 2), "rhizoctonia")
	)
	x <- unique(merge(pest, pests, by="name")[, c("hhid", "pest_species")])
	x <- aggregate(pest_species ~ hhid, x, function(i) paste(sort(i), collapse=";"))
	d4 <- merge(d4, x, by="hhid", all.x=TRUE)
	x <- merge(pest, diseases, by="name")
	x <- aggregate(disease ~ hhid, x, function(i) paste(sort(unique(unlist(strsplit(i, ";")))), collapse=";"))
	d4 <- merge(d4, x, by="hhid", all.x=TRUE)

	pesticides <- matrix(c(
		"Furadan", "insecticide", "carbofuran",
		"Furadan Liquido", "insecticide", "carbofuran",
		"Diafuran", "insecticide", "carbofuran",
		"Carboford", "insecticide", "unknown",
		"Regent", "insecticide", "fipronil",
		"Sherpa", "insecticide", "cypermethrin",
		"Tamaron", "insecticide", "methamidophos",
		"Monitor", "insecticide", "methamidophos",
		"Paration", "insecticide", "parathion",
		"Vidate", "insecticide", "oxamyl",
		"Laser", "insecticide", "unknown",
		"Sukkoi", "insecticide", "unknown",
		"Fastar", "insecticide", "unknown",
		"Precision", "insecticide", "unknown",
		"Presicion", "insecticide", "unknown",
		"Preshinshon", "insecticide", "unknown",
		"Carbomex", "insecticide", "unknown",
		"Fitoraz", "fungicide", "propineb;cymoxanil",
		"Antracol", "fungicide", "propineb",
		"Dithane", "fungicide", "mancozeb",
		"Dithone", "fungicide", "mancozeb",
		"Ditane", "fungicide", "mancozeb",
		"Mancosev", "fungicide", "mancozeb",
		"Manzate", "fungicide", "mancozeb",
		"Manzate (Polvo)", "fungicide", "mancozeb",
		"Galben", "fungicide", "benalaxyl;mancozeb",
		"Brestan", "fungicide", "fentin acetate",
		"Breston", "fungicide", "fentin acetate",
		"Ridomil", "fungicide", "metalaxyl;mancozeb",
		"Curzate", "fungicide", "cymoxanil;mancozeb",
		"Score", "fungicide", "difenoconazole",
		"Scort", "fungicide", "difenoconazole",
		"Folpan", "fungicide", "folpet",
		"Bumper", "fungicide", "propiconazole",
		"Attac", "fungicide", "unknown",
		"Polizan", "fungicide", "unknown",
		"Copravit", "fungicide", "copper oxychloride"
	), ncol=3, byrow=TRUE)
	pesticides <- data.frame(product=pesticides[,1], type=pesticides[,2], ai=pesticides[,3])
	pest <- merge(pest, pesticides, by="product")
	for (i in c("insecticide", "fungicide")) {
		p <- pest[pest$type == i, ]
		x <- aggregate(list(product=p$ai), p["hhid"], function(j) paste(sort(unique(unlist(strsplit(j, ";")))), collapse=";"))
		names(x)[2] <- paste0(i, "_product")
		x[[paste0(i, "_used")]] <- TRUE
		d4 <- merge(d4, x, by="hhid", all.x=TRUE)
		p <- p[!is.na(p$times) & p$times > 0, ]
		x <- aggregate(list(times=p$times), p["hhid"], function(j) as.integer(ceiling(max(j))))
		names(x)[2] <- paste0(i, "_times")
		d4 <- merge(d4, x, by="hhid", all.x=TRUE)
	}

	d3 <- merge(d3, d4, by="hhid", all.x=TRUE)
	d <- carobiner::bindr(d3, other)
	d <- merge(d, d1, by="hhid", all.x=TRUE)
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$planting_date <- "2006"

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
