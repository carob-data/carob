# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop by the household (ha).
# damaged_harvest: part of the harvest of the last season that was damaged by pests or diseases (%).
# storage_loss: part of the potatoes that were stored that was damaged in storage (%).
# seed_share: share of the variety in the potato seed (kg) planted by the household (%). In long.
# harvest_share: share of the variety in the potato harvest (kg) of the household (%). In long.
# seed_acquisition: how the seed of the variety was obtained (purchased, borrowed, exchanged or other). In long.

## NEW VALUES
# crop: ulluco (Ullucus tuberosus), oca (Oxalis tuberosa), mashua (Tropaeolum tuberosum), yacon (Smallanthus sonchifolius), arracacha (Arracacia xanthorrhiza)
# insecticide_product: aldicarb, methamidophos, benfuracarb, triflumuron, bacillus thuringiensis
# insecticide_implement: motorized sprayer
# animal: llama, alpaca

carob_script <- function(path) {

"
Estudio de Mercado para variedades resistentes, baculovirus y feromonas en Cajamarca, Cusco, Huánuco, Junin y La Libertad.

El Estudio de Mercado para variedades de papa resistentes, baculovirus y feromonas, se realizó en los departamentos Huánuco, Junin, Cuzco, La Libertad y Cajamarca, en cada departamento se consideró a cuatro comunidades de 25 encuestados cada una, haciendo un total de 500 agricultores encuestados. Las encuestas fueron tomadas del mes de Setiembre-Noviembre del 2003.
"

issues <- "
	Areas are for the crops grown in general, harvests for the last season; these may not always match.
	Area or seed (question 1) was probably converted with a fixed rate, such as 1000 kg potato seed per ha in La Libertad.
	The unit of seed_price is not given; it is assumed to be PEN per kg.
"

notes <- "
	The area unit is not given; ha is used as it gives normal potato seed rates (median 1200 kg/ha) and yields.
	One record per crop per household (500 households). The potato record also has the pests, inputs and prices.
	Potato yield is the total harvest of all varieties in the last season divided by the potato area.
	Potato yield is NA if the seed rate is below 300 (18) or above 4000 kg/ha (18), as the area is then not right.
	Potato yield is NA if below 1000 kg/ha (6), and if the area (87) or the harvest (4) is not known.
	Seed rates of other crops are NA below 10 or above 400 kg/ha (tuber crops: below 100 or above 4000 kg/ha).
	long has the potato varieties (last season and those planted since July 2002) and the livestock; the key is hhid.
	seed_share and harvest_share are given if the amounts are known for all varieties of the household.
	crop_price of potato is the mean of the varieties; the price per variety is in long.
	age and education are of the head of the household; farmer_gender is of the respondent.
	hh_size is the number of other persons in the house plus the respondent.
	insecticide_times is NA if more than one product was used; insecticide_cost is only for the products.
	Trade names were translated to active ingredients with the register of SENASA (Peru); others are 'unknown'.
	interview_date: day and month were swapped for households in El Rosal, Munchacap, Pampa Grande and Huaguin.
	29 households had no GPS; the mean of other households in the same village was used (geo_from_source is FALSE).
	The longitude of two households in Munchacap (78 degrees 37 minutes) was changed to 28 minutes, as for the others.
	Lluchubamba is not a district; it is in the district of Sitacocha.
	MISSING: fertilizer was not asked. Harvests of other crops were not asked.
	NOT PROCESSED
	Months of planting, harvest and storage in general, without a link to the last season or a year.
	Amount of seed of crops without an area, and harvest by variety: there is no area by variety.
	Insecticides and other products used in storage, and amounts stored.
	Location, slope, soil and distance of up to four fields; areas of forest and waste land.
	Frequency of frost, drought, hail, floods and pests; opinions about varieties, pheromones, baculovirus, pesticides and institutions.
"

	uri <- "doi:10.21223/P3/UISCBD"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 60
	)

	f <- ff[basename(ff) == "01_Encuesta Datos - Estudio de Mercado para variedades resistentes, baculovirus y feromonas.xlsx"]
	r <- carobiner::read.excel(f, col_types="text", na=c("", "."))
	r <- data.frame(r, check.names=FALSE)
	# empty rows at the end
	r <- r[!is.na(r$Codigo), ]

	## households
	# Excel serial number, or text such as "13-09-03" for 14 households
	when <- r[["Fecha de entrevista"]]
	i <- grepl("-", when)
	when[i] <- as.numeric(as.Date(when[i], "%d-%m-%y") - as.Date("1899-12-30"))
	when <- as.Date(as.numeric(when), origin="1899-12-30")
	# Day and month are swapped in four villages (e.g. 2003-01-12 is 1 December, the next interviews are of 16 December)
	i <- (r$Comunidad == "El Rosal" & format(when, "%d") == "12") |
		(r$Comunidad %in% c("Munchacap", "Pampa Grande", "Pampa Grande- Rogoday") & format(when, "%d") == "11") |
		(r$Comunidad == "Huaguin" & format(when, "%m-%d") %in% c("10-09", "11-09"))
	when <- as.character(when)
	when[i] <- format(as.Date(when[i], "%Y-%d-%m"))
	edu <- r$p73_instr
	grade <- as.numeric(ifelse(grepl("^[1-6]", edu), substr(edu, 1, 1), NA))
	d1 <- data.frame(
		hhid = r$Codigo,
		country = "Peru",
		adm1 = r$Departamento,
		adm2 = c("Huanuco"="Huánuco")[r$Provincia],
		adm3 = c("Lluchubamba"="Sitacocha")[r$Distrito],
		location = r$Comunidad,
		elevation = as.numeric(r$Altitud),
		interview_date = when,
		survey_year = 2003L,
		on_farm = TRUE,
		is_survey = TRUE,
		is_head = grepl("^Jef", r[["Relación Jefe de familia"]]),
		farmer_gender = c(M="male", F="female")[r$Sexo],
		age = as.numeric(r$p73_edad),
		education = ifelse(is.na(edu), NA, ifelse(grepl("rimaria", edu), "primary", ifelse(grepl("ecundaria", edu), "secondary",
			ifelse(grepl("Analfabet|sin inst", edu), "none", "higher")))),
		education_years = ifelse(grepl("Analfabet|sin inst", edu), 0, ifelse(grepl("ecundaria", edu), grade + 6, grade)),
		hh_size = as.numeric(r$p75_tot) + 1,
		cropland_fallow = as.numeric(r$p1areadescanso),
		grassland = as.numeric(sub("\\.$", "", r[["p1areapasto culti"]]))
	)
	i <- is.na(d1$adm2)
	d1$adm2[i] <- r$Provincia[i]
	i <- is.na(d1$adm3)
	d1$adm3[i] <- r$Distrito[i]
	d1$is_head[is.na(r[["Relación Jefe de familia"]])] <- NA
	# one sample per village
	d1$trial_id <- paste(d1$adm3, d1$location, sep="_")

	lonmin <- as.numeric(r$mintW)
	# error: with 37 these are outside of Usquil; the other households in the village have 28
	lonmin[r$Comunidad == "Munchacap"] <- 28
	d1$latitude <- round(carobiner::dms_to_dd(as.numeric(r$horaS), as.numeric(r$mintS), as.numeric(r$segS), hem="S"), 5)
	d1$longitude <- round(carobiner::dms_to_dd(as.numeric(r$horaW), lonmin, as.numeric(r$segW), hem="W"), 5)
	d1$geo_from_source <- !is.na(d1$latitude)
	# means of the households with coordinates in the same village
	i <- !d1$geo_from_source & d1$location == "Maraypata"
	d1$latitude[i] <- -10.1674
	d1$longitude[i] <- -76.1068
	i <- !d1$geo_from_source & grepl("Pampa Grande", d1$location)
	d1$latitude[i] <- -7.9100
	d1$longitude[i] <- -78.6200
	d1$geo_uncertainty <- ifelse(d1$geo_from_source, 100, 3000)
	d1$geo_source <- ifelse(d1$geo_from_source, "GPS", "mean of other households in the village")

	## crops
	crops <- c(papa="potato", maiz="maize", trigo="wheat", cebada="barley", haba="faba bean", habas="faba bean", arverja="pea",
		olluco="ulluco", oca="oca", mashua="mashua", chocho="tarwi", tarwi="tarwi", frijol="common bean", quinua="quinoa", col="cabbage",
		hortalizas="vegetable", zanahoria="carrot", avena="oats", calabaza="pumpkin", zapallo="pumpkin", cereales="cereal",
		lenteja="lentil", yacon="yacon", granadilla="sweet granadilla", linaza="linseed", arracacha="arracacha",
		descanso="none", barbechos="none", pasto="pasture", pastos="pasture", alfalfa="lucerne", centeno="rye", ajo="garlic")
	names(r)[names(r) == "P1cultivo1"] <- "p1cultivo1"
	d2 <- lapply(1:5, \(i) data.frame(
		hhid = r$Codigo,
		crop = crops[tolower(r[[paste0("p1cultivo", i)]])],
		# one area is "0..5"
		crop_area = as.numeric(gsub("..", ".", r[[paste0("p1areacul", i)]], fixed=TRUE)),
		seed = as.numeric(r[[paste0("p1cantcul", i, "(kg)")]]),
		land_tenure = c("owned", "sharecropped", "rented")[as.integer(r[[paste0("p1tenencia", i)]])],
		irrigated = r[[paste0("p1riego", i)]] == "1"
	))
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$crop), ]
	d2$seed_rate <- d2$seed / d2$crop_area
	d2$seed <- NULL
	tuber <- d2$crop %in% c("potato", "ulluco", "oca", "mashua", "yacon", "arracacha")
	d2$seed_rate[which(!tuber & (d2$seed_rate < 10 | d2$seed_rate > 400))] <- NA
	d2$seed_rate[which(tuber & (d2$seed_rate < 100 | d2$seed_rate > 4000))] <- NA

	## potato, last season (kg)
	pest <- sapply(r[, c("p19_daño1", "p19_daño2")], as.integer)
	pest[pest > 4] <- NA
	rot <- grepl("pudric", tolower(r$p19_otro))
	moth <- rowSums(pest == 1, na.rm=TRUE) > 0
	weevil <- rowSums(pest == 2, na.rm=TRUE) > 0
	blight <- rowSums(pest == 3, na.rm=TRUE) > 0
	before <- crops[tolower(r$p11_antes)]
	before2 <- crops[tolower(r[["p11_dos+antes"]])]
	after <- crops[tolower(r$p11_siguiente)]
	d3 <- data.frame(
		hhid = r$Codigo,
		crop = "potato",
		planted = as.numeric(r$p19_cant_sem_tot),
		harvest = as.numeric(r$p19_cant_cos_tot),
		damaged_harvest = 100 * as.numeric(r$p19_cant_dañ_tot) / as.numeric(r$p19_cant_cos_tot),
		storage_loss = 100 * as.numeric(ifelse(r$p21_cant_dañ_tot == "p", NA, r$p21_cant_dañ_tot)) / as.numeric(r$p21_cant_alm_tot),
		pest_species = gsub("^;", "", paste0(ifelse(moth, "potato tuber moth", ""), ifelse(weevil, ";Andean potato weevil", ""))),
		disease = gsub("^;", "", paste0(ifelse(blight, "potato late blight", ""), ifelse(rot, ";tuber rot", ""))),
		previous_crop = before,
		crop_rotation = ifelse(is.na(before) | is.na(before2) | is.na(after), NA, paste(before2, before, "potato", after, sep=";")),
		seed_price = as.numeric(r$p67_cuanto_paga),
		crop_price = rowMeans(sapply(1:4, \(i) as.numeric(r[[paste0("p19_prec_venta", i)]])), na.rm=TRUE),
		currency = "PEN",
		yield_part = "tubers",
		yield_isfresh = TRUE
	)
	# more damaged than harvested, or no harvest
	d3$damaged_harvest[which(d3$damaged_harvest > 100)] <- NA
	d3$storage_loss[is.nan(d3$storage_loss)] <- NA
	d3$pest_species[d3$pest_species == ""] <- NA
	d3$disease[d3$disease == ""] <- NA
	d3$crop_price[is.nan(d3$crop_price) | d3$crop_price == 0] <- NA

	## insecticides used on potato in the field
	# Active ingredients from https://www.senasa.gob.pe/senasa/descargasarchivos/jer/SUB_SEC_NOR/ANEXO%201.PDF
	# Well-known products of international companies (e.g. Temik, Baytroid, Decis, Vidate) are not checked.
	ai <- c(furadan="carbofuran", "furadan 4f"="carbofuran", furadan4f="carbofuran", "furadan 5g"="carbofuran", carbofuran="carbofuran",
		curater="carbofuran", carbodan="carbofuran", larbodan="carbofuran", carbofor="carbofuran", tamaron="methamidophos",
		monofos="methamidophos", stermin="methamidophos", sukoi="methamidophos", memor="methamidophos", temik="aldicarb",
		sherpa="cypermethrin", arribo="cypermethrin", machazo="cypermethrin", parathion="parathion", folidol="parathion", baytroid="cyfluthrin",
		buldock="beta-cyfluthrin", "aldrín"="aldrin", oncol="benfuracarb", alsistin="triflumuron", eltra="carbosulfan", force="tefluthrin",
		karate="lambda-cyhalothrin", cipermex="alpha-cypermethrin", fastac="alpha-cypermethrin", decis="deltamethrin", ambush="permethrin",
		pounce="permethrin", belmark="fenvalerate", "dipel x"="bacillus thuringiensis", gusadril="diazinon", hortene="acephate", regent="fipronil",
		vidate="oxamyl", "cebín"="carbaryl")
	p <- lapply(1:3, \(i) data.frame(
		hhid = r$Codigo,
		product = tolower(r[[paste0("p23_prod", i)]]),
		times = as.integer(r[[paste0("p23_aplic_prod", i)]]),
		# kg or liter x price per kg or liter
		cost = as.numeric(r[[paste0("p23_cant_prod", i)]]) * as.numeric(r[[paste0("p23_prc_prod", i)]])
	))
	p <- do.call(rbind, p)
	p <- p[!is.na(p$product), ]
	p$ai <- ai[p$product]
	p$ai[is.na(p$ai)] <- "unknown"
	pa <- aggregate(p["ai"], p["hhid"], \(i) paste(sort(unique(i)), collapse=";"))
	names(pa)[2] <- "insecticide_product"
	pb <- aggregate(p["times"], p["hhid"], \(i) ifelse(length(i) == 1, i, NA))
	names(pb)[2] <- "insecticide_times"
	pc <- aggregate(p["cost"], p["hhid"], sum)
	d3 <- merge(d3, pa, by="hhid", all.x=TRUE)
	d3 <- merge(d3, pb, by="hhid", all.x=TRUE)
	d3 <- merge(d3, pc, by="hhid", all.x=TRUE)

	how <- data.frame(hhid=r$Codigo, insecticide_implement=c("backpack sprayer", "backpack sprayer", "manual", "unknown")[as.integer(r$p24_comoaplica)])
	how$insecticide_implement[grepl("moto", r$p24_otro)] <- "motorized sprayer"
	how$insecticide_implement[grepl("prestada", r$p24_otro)] <- "backpack sprayer"
	d3 <- merge(d3, how, by="hhid")
	# not known if they describe how they apply insecticide but do not mention a product
	d3$insecticide_used <- ifelse(!is.na(d3$insecticide_product), TRUE, ifelse(is.na(d3$insecticide_implement), FALSE, NA))
	d3$insecticide_product[!d3$insecticide_used] <- "none"
	d3$insecticide_implement[is.na(d3$insecticide_used)] <- NA

	## varieties of potato (long)
	v <- lapply(1:4, \(i) data.frame(
		hhid = r$Codigo,
		variety = r[[paste0("p19_var", i)]],
		seed = as.numeric(r[[paste0("p19_cant_sem", i)]]),
		harvest = as.numeric(r[[paste0("p19_cant_cos", i)]]),
		damaged = as.numeric(r[[paste0("p19_cant_dañ", i)]]),
		crop_price = as.numeric(r[[paste0("p19_prec_venta", i)]])
	))
	v <- do.call(rbind, v)
	s <- lapply(1:5, \(i) data.frame(
		hhid = r$Codigo,
		variety = r[[paste0("p52_var", i)]],
		seed_source = c("own", "relatives", "neighbours", "other community", "market", "NGO", "seed producer", "other")[as.integer(r[[paste0("p52_don_var", i)]])],
		seed_acquisition = c("purchased", "borrowed", "exchanged", "other")[match(r[[paste0("p52_como_var", i)]], 1:4)]
	))
	s <- do.call(rbind, s)
	# different spellings of the same variety
	spell <- c("Amarilla Tumbay"="Amarilla Tumbay", "Amarillo Tumbay"="Amarilla Tumbay", "Amarilla Peruanita"="Peruanita", "Cipa Viru"="Cipa-Viru",
		"Maria Wanca"="Maria Huanca", "Maria Wanka"="Maria Huanca", "M'aqtillo"="Maqtillo", "Qompis"="Q'ompis", "C'usi"="Cusi",
		"Cúsi"="Cusi", "Shaulina"="Chaulina", "Turpina"="Tulpina", "Wamantanga"="Huamantanga", "Ishcopuru"="Ishcopuro",
		"Yanahualgra"="Yanahuacgra", "Yurac Suytú"="Yuraq Suytú", "Papa Comun"="Comun", "Papa Común"="Comun", "Mezcla"="mixture")
	v$variety <- gsub("´", "'", carobiner::fix_name(v$variety, "title"))
	s$variety <- gsub("´", "'", carobiner::fix_name(s$variety, "title"))
	i <- v$variety %in% names(spell)
	v$variety[i] <- spell[v$variety[i]]
	i <- s$variety %in% names(spell)
	s$variety[i] <- spell[s$variety[i]]
	# "cero" is none
	v <- v[!is.na(v$variety) & v$variety != "Cero", ]
	s <- s[!is.na(s$variety) & s$variety != "Cero", ]
	# a variety is mentioned twice by a few households
	s <- s[!duplicated(s[, c("hhid", "variety")]), ]

	# ave() gives NA if an amount is missing for one of the varieties
	v$seed_share <- 100 * v$seed / ave(v$seed, v$hhid, FUN=sum)
	v$harvest_share <- 100 * v$harvest / ave(v$harvest, v$hhid, FUN=sum)
	v$damaged_harvest <- 100 * v$damaged / v$harvest
	v$damaged_harvest[which(v$damaged_harvest > 100 | v$harvest == 0)] <- NA
	v$crop_price[which(v$crop_price == 0)] <- NA
	v <- v[!duplicated(v[, c("hhid", "variety")]), ]
	vs <- merge(v[, c("hhid", "variety", "seed_share", "harvest_share", "damaged_harvest", "crop_price")], s, by=c("hhid", "variety"), all=TRUE)
	vs$currency <- ifelse(is.na(vs$crop_price), NA, "PEN")

	# varieties of the household; those of the last season come first
	va <- rbind(v[, c("hhid", "variety")], s[, c("hhid", "variety")])
	va <- aggregate(va["variety"], va["hhid"], \(i) paste(unique(i), collapse=";"))
	va$crop <- "potato"

	## livestock (long)
	animals <- c(vacunos="cattle", ovinos="sheep", ovejas="sheep", cerdos="pig", aves="poultry", gallinas="chicken", cuyes="guinea pig",
		burros="donkey", burro="donkey", caballos="horse", equino="horse", yegua="horse", mulas="mule", llama="llama", alpaca="alpaca",
		caprino="goat", caprinos="goat", conejo="rabbit", conejos="rabbit", pavos="turkey")
	a <- lapply(1:5, \(i) data.frame(
		hhid = r$Codigo,
		animal = animals[tolower(r[[paste0("p77_gan", i)]])],
		heads = as.numeric(r[[paste0("p77_cab_gan", i)]])
	))
	a <- do.call(rbind, a)
	a <- a[!is.na(a$animal) & !is.na(a$heads), ]
	a <- aggregate(a["heads"], a[c("hhid", "animal")], sum)

	dlong <- carobiner::bindr(vs, a)

	## combine
	d <- merge(d2, d3, by=c("hhid", "crop"), all.x=TRUE)
	d <- merge(d, va, by=c("hhid", "crop"), all.x=TRUE)
	d <- merge(d1, d, by="hhid")

	# potato: seed and harvest of the last season
	i <- d$crop == "potato"
	rate <- d$planted / d$crop_area
	rate[which(rate == 0)] <- NA
	d$yield <- d$harvest / d$crop_area
	# the area is not that of the last season, or the numbers are wrong
	bad <- which(rate < 300 | rate > 4000)
	d$yield[bad] <- NA
	d$yield[which(d$yield < 1000)] <- NA
	rate[bad] <- NA
	d$seed_rate[i] <- rate[i]
	d$insecticide_cost <- d$cost / d$crop_area
	d$cost <- d$planted <- d$harvest <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
