# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# intervention_group: TRUE if the household is in the intervention group of the Anemia Zero project, FALSE for the control group
# harvest_seed_ratio: harvested amount divided by the amount of seed that was planted (kg/kg)

carob_script <- function(path) {

"
Linea de salida de Conocimientos, Actitudes y Prácticas (CAP) sobre Deficiencia de Hierro (Anemia) en familias productoras de papa en la Sierra de La Libertad (September - October)

Through a gender-responsive pilot intervention, the project Anemia Zero is contributing to improve food security, nutrition, gender equality, and empowerment in potato-based production systems in high Andean regions of Peru (Curgos and Julcan Districts, Province Sanchez Carrion, Department of La Libertad) and to scale agricultural and nutrition innovations in coordination with the social protection programs (SPP) Juntos and Cuna Mas (both overseen by the Ministry of Development and Social Inclusion (MIDIS), as well as with other stakeholders. This survey was conducted between September 28th and October 21st, 2021 to evaluate changes in knowledge, attitude and practices corresponding to Anemia among 242 potato producing households (142 households from the intervention group and 100 households from the control group). The survey  presented 75 questions divided in the following sections: (1) Informed consent (2 questions), (A) Socioeconomic information from both parents and children (50 questions), (B) knowledge, attitude and practices corresponding to Anemia (31 questions), (C) crop production aspects (48 questions).
"

issues <- "
	Codes were renumbered after the baseline (G3RMSH): equal codes are different households.
	Half of the potato yields are exactly 10 or 20 t/ha; the answers are rounded or perhaps completed by the interviewer.
	It is not stated if maize, faba bean and pea were harvested dry or green.
"

notes <- "
	Endline of a study with G3RMSH as the baseline; variables and rules are the same in both scripts.
	hhid is the ID, because 22 household codes (P03) are used for two households.
	Seventeen households without crops are not included.
	yield is harvest divided by the reported area of the crop (m2 or ha).
	If a household had only one crop, the reported total area is used (37 records).
	Areas computed from seed amounts (at 1500 kg/ha for potato) are not used (356 varieties, 185 crops).
	Potato records with several varieties are household totals; the varieties also have their own records.
	arroba is 11.5 kg and a sack is 80 kg, as in the file.
	34 yields are set to NA (9 too low, 25 too high; 9 of potato, 9 of quinoa, 8 of tarwi).
	The limits are 2 to 60 t/ha for potato, 0.5 to 12 for maize, and at least 0.3 for other crops.
	The highest yields are 8 t/ha for quinoa, 7 for tarwi and lentil, and 6.5 for faba bean.
	15 harvest_seed_ratio values below 2, or above 60 for potato, are set to NA.
	percentage_sold is from classes; more than half is 75% and less than a quarter is 12.5%.
	Interview dates outside the survey period are corrected (3) or given as 2021-10 (3).
	planting_date and harvest_date are the years of the campaign (2020/2021) in the questionnaire.
	age, education and farmer_gender are of the respondent, mostly the mother of the child.
	The clones of the project (Puño de Hierro) have no names in the data.
	Coordinates are the centers of the districts; the province was wrong for 24 households.
	heads (in long) is the number of animals of the household.
	NOT PROCESSED
	Harvest amounts without an area (only used for harvest_seed_ratio).
	Seed amounts of clones and Huevo de Indio planned for the next season; new vegetable crops.
	Animals sold and consumed, milk and eggs; home appliances, social programs and health insurance.
	Questions on anemia, nutrition, training and food of the child.
"

	uri <- "doi:10.21223/KYD5D7"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; IIN",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;harvest_seed_ratio",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Cursor Grok 4.7; Claude Opus 5.6",
		carob_completion = 70
	)

	f <- ff[basename(ff) == "01_DataSet_CAP Anemia - La Libertad 2021 - Linea de Salida v2.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))
	# the rows without ID below the table have the codes of the answers
	r <- data.frame(r[!is.na(r$ID), ], check.names=FALSE)

	# respondent: the mother or the father (six are grandparents or aunts; their age and education are not known)
	mother <- r$P11 == "Madre"
	father <- r$P11 == "Padre"

	# the survey was from 28 September to 21 October 2021; other months are typing errors, and days 15 and 16 must be in October
	date <- trimws(r$P04)
	date[date == "44480"] <- "11/10/2021"
	date[date == "44483"] <- "14/10/2021"
	date[date == "15/05/2021"] <- "15/10/2021"
	date[date == "16/04/2021"] <- "16/10/2021"
	date <- gsub("/21$", "/2021", gsub("-", "/", date))
	date <- as.character(as.Date(date, "%d/%m/%Y"))
	# "10/09/2021", "05/09/2021" and "11/20/2021"
	date[is.na(date) | (date < "2021-09-28")] <- "2021-10"

	education <- data.frame(
		school = c("Sin Instrucción", "Primaria Incompleta", "Primaria Completa", "Secundaria Incompleta", "Secundaria Completa", "Técnico", "Superior"),
		education = c("none", "incomplete primary", "primary", "incomplete secondary", "secondary", "technical", "higher")
	)

	d1 <- data.frame(
		hhid = r$ID,
		intervention_group = r$Grupo == "Intervenido",
		interview_date = date,
		adm1 = "La Libertad",
		# the province is wrong for 24 households (Curgos and Huamachuco are in Sanchez Carrion)
		adm2 = ifelse(trimws(r$P08c) == "Julcan", "Julcán", "Sánchez Carrión"),
		adm3 = gsub("Julcan", "Julcán", trimws(r$P08c)),
		location = trimws(r$P08d),
		farmer_gender = ifelse(r$P10 == "Femenino", "female", "male"),
		age = ifelse(mother, as.numeric(r$P15), ifelse(father, as.numeric(gsub("madre soltera", NA, r$P23)), NA)),
		school = ifelse(mother, r$P16, ifelse(father, r$P24, NA)),
		hh_child_5 = as.numeric(r$P22),
		work_father = r$P26,
		work_mother = r$P19a,
		cropland_used = r$P86a
	)
	# "1 1/2 hectareas" is 0.5 in the file
	d1$cropland_used[r$P86 == "1 1/2 hectareas"] <- 1.5
	# "44 hectareas" and "6 m" are not clear
	d1$cropland_used[r$P86 %in% c("44 hectareas", "6 m")] <- NA
	d1 <- merge(d1, education, by="school", all.x=TRUE)
	d1$school <- NULL

	# activities of the father and mother that give most income
	work <- data.frame(
		name = c("Agricultura", "agricultura", "Agricultura -Ladrillero", "Agricultura-construcción", "Agricultura-Trabaja Peru", "carpinteria", "comercio", "conductor", "construcción", "Docente", "mecánico", "minería", "panadería", "trabajo eventual", "crianza de animales", "crianza de animales y agricultura", "crianza de animales y tejido", "crianza de cuyes y venta de leche", "facilitadora de Cuna Mas", "ganaderia", "lavando ropa", "Limpieza", "promotora de Pronoid", "tejidos", "tienda", "Trabajos eventuales", "venta de comida", "venta de leche", "venta de quesos", "venta de ropa", "Venta de sus animales", "venta de tejidos"),
		source = c("crops", "crops", "crops;brick making", "crops;construction", "crops;public works", "carpentry", "trade", "driver", "construction", "teacher", "mechanic", "mining", "bakery", "casual labour", "livestock", "crops;livestock", "livestock;weaving", "livestock", "social program", "livestock", "laundry", "cleaning", "social program", "weaving", "trade", "casual labour", "food sales", "livestock", "livestock", "trade", "livestock", "weaving")
	)
	d1$hh_income_source <- paste(work$source[match(trimws(d1$work_father), work$name)], work$source[match(trimws(d1$work_mother), work$name)], sep=";")
	d1$hh_income_source <- sapply(strsplit(d1$hh_income_source, ";"), \(i) paste(unique(i[i != "NA"]), collapse=";"))
	d1$hh_income_source[d1$hh_income_source == ""] <- NA
	d1$work_father <- d1$work_mother <- NULL

	# weight of an arroba and of a sack as used in this dataset (e.g. "40 arrobas" is 0.46 ton and "20 sacos" is 1.6 ton)
	kg <- data.frame(unit = c("arroba", "saco", "kg"), kg = c(11.5, 80, 1))

	# Crops. The answer to "how much seed do you plant (area)" is an area for some, and a seed amount for others.
	# For seed amounts, the area in the file is computed with a fixed seed rate (1500 kg/ha for potato). These areas are not used.
	d2 <- lapply(1:3, function(i) {
		seed <- tolower(trimws(r[[c("P89", "P90", "P91")[i]]]))
		data.frame(
			hhid = r$ID,
			n = rowSums(!is.na(r[, c("P85a", "P85b", "P85c", "P85d", "P85e")])),
			total = r$P86a,
			name = trimws(r[[c("P87a.Cultivo 1", "P87b.Cultivo 2", "P87c.Cultivo 3")[i]]]),
			seed = sub("1/2 ", "0.5 ", seed),
			area = ifelse(grepl("m2|hect|^1200$", seed), r[[c("P89has", "P90has", "P91has")[i]]], NA),
			harvest = 1000 * r[[c("P93ton", "P94ton", "P95ton")[i]]]
		)
	})
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$name), ]
	# if there is only one crop, its area is the total area
	i <- which((d2$n == 1) & !duplicated(d2$hhid) & !duplicated(d2$hhid, fromLast=TRUE) & is.na(d2$area))
	d2$area[i] <- d2$total[i]

	d2$unit <- ifelse(grepl("arr", d2$seed), "arroba", ifelse(grepl("saco", d2$seed), "saco", ifelse(grepl("kg", d2$seed), "kg", NA)))
	d2 <- merge(d2, kg, by="unit", all.x=TRUE)
	d2$seed <- as.numeric(gsub("[^0-9.]", "", ifelse(is.na(d2$unit), NA, d2$seed))) * d2$kg
	d2$harvest_seed_ratio <- d2$harvest / d2$seed
	d2$yield <- d2$harvest / d2$area
	d2$seed_rate <- d2$seed / d2$area

	crops <- data.frame(
		name = c("papa", "arveja", "cebada", "chocho", "espinaca", "haba", "lenteja", "lino", "maíz", "ñuña", "quinua", "quiwicha", "repollo", "trigo"),
		crop = c("potato", "pea", "barley", "tarwi", "spinach", "faba bean", "lentil", "linseed", "maize", "common bean", "quinoa", "foxtail amaranth", "cabbage", "wheat"),
		# lowest and highest yield (kg/ha) that is accepted
		low = c(2000, 300, 300, 300, 300, 300, 300, 300, 500, 300, 300, 300, 300, 300),
		high = c(60000, 10000, 12000, 7000, 40000, 6500, 7000, 4000, 12000, 9000, 8000, 8000, 80000, 12000),
		yield_part = c("tubers", "seed", "grain", "seed", "leaves", "seed", "seed", "seed", "grain", "seed", "seed", "seed", "leaves", "grain")
	)
	d2 <- merge(d2, crops, by="name", all.x=TRUE)
	# potato varieties given as crop
	d2$variety <- ifelse(is.na(d2$crop), d2$name, NA)
	d2$crop[is.na(d2$crop)] <- "potato"
	d2$yield_part[d2$crop == "potato"] <- "tubers"
	d2$low[is.na(d2$low)] <- 2000
	d2$high[is.na(d2$high)] <- 60000
	i <- which((d2$yield < d2$low) | (d2$yield > d2$high))
	d2[i, c("yield", "seed_rate")] <- NA

	# Varieties of potato. The areas in the file are also computed from the amount of seed, except for three records in m2.
	d3 <- lapply(1:3, function(i) {
		seed <- tolower(trimws(r[[c("P104", "P105", "P106")[i]]]))
		data.frame(
			hhid = r$ID,
			variety = tolower(trimws(r[[c("P99", "P100", "P101")[i]]])),
			seed = seed,
			area3 = ifelse(grepl("m2", seed), r[[c("P104a.has", "P105a.has", "P106a.has")[i]]], NA),
			harvest = 1000 * r[[c("P107a.tons", "P108a.tons", "P109a.tons")[i]]],
			sold = r[[c("P111", "P114", "P117")[i]]]
		)
	})
	d3 <- do.call(rbind, d3)
	d3 <- d3[!is.na(d3$variety) & (d3$variety != "no sembre"), ]
	d3$unit <- ifelse(grepl("arr", d3$seed), "arroba", ifelse(grepl("saco", d3$seed), "saco", ifelse(grepl("kg", d3$seed), "kg", NA)))
	d3 <- merge(d3, kg, by="unit", all.x=TRUE)
	d3$seed <- as.numeric(gsub("[^0-9.]", "", ifelse(is.na(d3$unit), NA, d3$seed))) * d3$kg
	d3$ratio3 <- d3$harvest / d3$seed
	d3$yield3 <- d3$harvest / d3$area3
	# "more than half" and "less than a quarter" are taken as 75 and 12.5
	sold <- data.frame(
		sold = c("Todo", "Mas de la mitad", "La Mitad", "La Cuarta Parte", "Menos de la cuarta parte", "Nada"),
		percentage_sold = c(100, 75, 50, 25, 12.5, 0)
	)
	d3 <- merge(d3, sold, by="sold", all.x=TRUE)
	d3$crop <- "potato"
	d3 <- d3[, c("hhid", "crop", "variety", "area3", "yield3", "ratio3", "percentage_sold")]

	# Combine crops and varieties. The potato area is for one variety if that is named, or if the household has only one.
	# Otherwise it is the area of all varieties of the household, and that is kept as a separate record.
	v <- aggregate(variety ~ hhid, data=d3, \(i) paste(sort(i), collapse=";"))
	names(v)[2] <- "varieties"
	d2 <- merge(d2, v, by="hhid", all.x=TRUE)
	i <- (d2$crop == "potato") & is.na(d2$variety)
	d2$variety[i] <- d2$varieties[i]
	several <- grepl(";", d2$variety)
	# the seed and harvest of these are also in the records by variety
	d2$harvest_seed_ratio[several] <- NA
	d2 <- d2[!(several & is.na(d2$area)), ]
	d2 <- d2[, c("hhid", "crop", "variety", "area", "yield", "seed_rate", "harvest_seed_ratio")]

	d <- merge(d2, d3, by=c("hhid", "crop", "variety"), all=TRUE)
	d$field_size <- ifelse(is.na(d$area), d$area3, d$area)
	d$yield <- ifelse(is.na(d$area), d$yield3, d$yield)
	d$harvest_seed_ratio <- ifelse(is.na(d$ratio3), d$harvest_seed_ratio, d$ratio3)
	d$area <- d$area3 <- d$yield3 <- d$ratio3 <- NULL
	# not possible, or an error in the amount of seed or harvest
	i <- which((d$harvest_seed_ratio < 2) | ((d$crop == "potato") & (d$harvest_seed_ratio > 60)))
	d$harvest_seed_ratio[i] <- NA

	d$variety <- gsub("^clones$", "puño de hierro", d$variety)
	d$variety <- gsub(";clones", ";puño de hierro", d$variety)
	d$variety <- gsub("(^|[ ;])([a-z])", "\\1\\U\\2", d$variety, perl=TRUE)
	d$variety <- gsub(" De ", " de ", gsub("Unica", "Única", d$variety))

	d <- merge(d, crops[, c("crop", "yield_part")], by="crop", all.x=TRUE)
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d <- merge(d1, d, by="hhid")

	# centers of the districts
	geo <- data.frame(
		adm3 = c("Curgos", "Huamachuco", "Julcán"),
		longitude = c(-77.9551, -78.0522, -78.4615),
		latitude = c(-7.845, -7.8343, -8.0713),
		geo_uncertainty = c(5600, 11500, 8400)
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_source <- "https://github.com/juaneladio/peru-geojson"

	d$country <- "Peru"
	d$hhid <- as.character(d$hhid)
	# one record is a crop or variety of a household
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$survey_year <- 2021L
	# the campaign of 2020/2021
	d$planting_date <- "2020"
	d$harvest_date <- "2021"

	# number of animals
	animals <- data.frame(
		code = c("VC", "CA", "BU", "OV", "CE", "CB", "CO", "CU", "PA", "GA"),
		animal = c("cattle", "horse", "donkey", "sheep", "pig", "goat", "rabbit", "guinea pig", "duck", "chicken")
	)
	dlong <- lapply(1:10, function(i) {
		data.frame(hhid = as.character(r$ID), animal = animals$animal[i], heads = r[[paste0("P129", animals$code[i], "1")]])
	})
	dlong <- do.call(rbind, dlong)
	dlong <- dlong[!is.na(dlong$heads) & (dlong$hhid %in% d$hhid), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
