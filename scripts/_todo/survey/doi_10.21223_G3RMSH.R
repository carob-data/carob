# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# intervention_group: TRUE if the household is in the intervention group of the Anemia Zero project, FALSE for the control group
# harvest_seed_ratio: harvested amount divided by the amount of seed that was planted (kg/kg)

carob_script <- function(path) {

"
Linea de base de Conocimientos, Actitudes y Prácticas (CAP) sobre Deficiencia de Hierro (Anemia) en familias productoras de papa en la Sierra de La Libertad

Through a gender-responsive pilot intervention, the project Anemia Zero is contributing to improve food security, nutrition, gender equality, and empowerment in potato-based production systems in high Andean regions of Peru (Curgos and Julcan Districts, Province Sanchez Carrion, Department of La Libertad) and to scale agricultural and nutrition innovations in coordination with the social protection programs (SPP) Juntos and Cuna Mas (both overseen by the Ministry of Development and Social Inclusion (MIDIS), as well as with other stakeholders. This survey was conducted between October 10th and December 21st, 2020 to measure current knowledge, attitude and practices corresponding to Anemia among 242 potato producing households (142 households from the intervention group and 100 households from the control group. The survey presented 75 questions divided in the following sections: (1) Informed consent (2 questions), (A) Socioeconomic information from both parents and children (21 questions), (B) knowledge, attitude and practices corresponding to Anemia (31 questions), (C) crop production aspects (20 questions).
"

issues <- "
	Codes were renumbered in the endline (KYD5D7): equal codes are different households.
"

notes <- "
	Baseline of a study with KYD5D7 as the endline; variables and rules are the same in both scripts.
	Only 10 yields: households with potato as the only crop, and a reported total area.
	The areas by variety (247 records) are computed with 1500 kg of seed per ha, and are not used.
	The reported total area is the area that is usually sown (including pasture).
	Potato records with two varieties are household totals; the varieties also have their own records.
	arroba is 11.5 kg, as in the endline; this file uses 11.34 kg.
	harvest_seed_ratio is NA for 30 sacks of seed (B-FP067), as the weight of the sack is not clear.
	Households that did not plant potato in the last campaign are not included.
	crop_amount_sold is zero if the farmer answered that the potatoes are only for consumption.
	Interview dates in April and August 2020 are outside the survey period and given as 2020-12 and 2020-10.
	planting_date and harvest_date are the years of the last campaign before the survey (2019/2020).
	age, education and farmer_gender are of the respondent, mostly the mother of the child.
	hh_income_source is the main occupation of the father.
	Coordinates are the centers of the districts. The control group is in Huamachuco.
	NOT PROCESSED
	Harvest amounts without an area (only used for harvest_seed_ratio); amounts for consumption and seed.
	Other crops of the household (only names); number of children under 3; varieties for the next season.
	Questions on anemia, nutrition and food of the child.
"

	uri <- "doi:10.21223/G3RMSH"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; IIN",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "harvest_seed_ratio;yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "01_DataSet_CAP Anemia - La Libertad 2021 - Linea de Base v3.xlsx"]
	r <- data.frame(carobiner::read.excel(f), check.names=FALSE)
	# the first row has the short variable names; it is missing for the area of variety 3
	names(r) <- unlist(r[1, ])
	names(r)[is.na(names(r))] <- "P73.Has"
	r <- r[-1, ]

	# respondent: the mother or the father (six are other relatives; their age and education are not known)
	mother <- r$P11 == "Madre"
	father <- r$P11 == "Padre"

	# the survey was from 10 October to 21 December 2020
	date <- gsub("\\.", "", trimws(r$P04))
	i <- grepl("^2020|^[0-9]{5}$", date)
	date[i] <- "07-12-2020"
	date <- as.character(as.Date(date, "%d-%m-%Y"))
	# the interviews before and after these two were in October and December
	date[date == "2020-08-25"] <- "2020-10"
	date[date == "2020-04-14"] <- "2020-12"

	education <- data.frame(
		school = c("Sin Instrucción", "Primaria Incompleta", "Primaria Completa", "Secundaria Incompleta", "Secundaria Completa", "Técnico", "Superior"),
		education = c("none", "incomplete primary", "primary", "incomplete secondary", "secondary", "technical", "higher")
	)
	# occupation of the father
	work <- data.frame(
		work = c("Agricultor", "Agricultura", "Agricultura-Mecánica", "Ayudante de mecánica", "Carpintero", "Chofer /agricultura", "Conductor", "Construcción", "Docente y Agricultura", "Minería"),
		hh_income_source = c("crops", "crops", "crops;mechanic", "mechanic", "carpentry", "driver;crops", "driver", "construction", "teacher;crops", "mining")
	)

	d1 <- data.frame(
		hhid = trimws(r$P03),
		intervention_group = r$GR == "Intervenido",
		interview_date = date,
		adm1 = "La Libertad",
		adm2 = trimws(r$P08.b),
		adm3 = trimws(r$P08.c),
		# spelled as in the endline
		location = gsub("Huayllahual", "Huayllagual", trimws(r$P08.d)),
		farmer_gender = ifelse(r$P10 == "Femenino", "female", "male"),
		age = ifelse(mother, as.numeric(r$P15), ifelse(father, as.numeric(r$P20), NA)),
		school = ifelse(mother, r$P16, ifelse(father, r$P21, NA)),
		work = trimws(r$P22),
		cropland_used = as.numeric(r$P55a)
	)
	d1 <- merge(d1, education, by="school", all.x=TRUE)
	d1 <- merge(d1, work, by="work", all.x=TRUE)
	d1$school <- d1$work <- NULL

	# Potato varieties. The area in the file (e.g. P61.Has) is the amount of seed divided by 1500 kg/ha.
	d2 <- lapply(1:3, function(i) {
		seed <- tolower(trimws(r[[c("P61", "P67", "P73")[i]]]))
		harvest <- 1000 * as.numeric(r[[c("P62a", "P68a", "P74a")[i]]])
		sold <- 1000 * as.numeric(r[[c("P63a", "P69a", "P75a")[i]]])
		text <- r[[c("P63", "P69", "P75")[i]]]
		data.frame(
			hhid = trimws(r$P03),
			variety = trimws(r[[c("P57", "P58", "P59")[i]]]),
			source = trimws(r[[c("P60", "P66", "P72")[i]]]),
			seed = seed,
			harvest = harvest,
			crop_amount_sold = ifelse(is.na(sold) & !is.na(harvest) & grepl("consumo|vende|venta", text), 0, sold)
		)
	})
	d2 <- do.call(rbind, d2)
	# not planted in the last campaign, or no land
	d2 <- d2[!is.na(d2$variety) & !grepl("no sembr", d2$variety) & !(is.na(d2$seed) & is.na(d2$harvest)) & !grepl("no hemos sembrado|no sembr", d2$seed), ]
	d2$variety <- gsub("Huevo de indio", "Huevo de Indio", d2$variety)
	d2$variety <- gsub("Raíz de palo", "Raíz de Palo", d2$variety)

	arroba <- grepl("arrob", d2$seed)
	d2$seed <- as.numeric(gsub("[^0-9.]", "", ifelse(arroba | grepl("kg", d2$seed), d2$seed, NA)))
	d2$seed <- d2$seed * ifelse(arroba, 11.5, 1)
	d2$harvest_seed_ratio <- d2$harvest / d2$seed
	d2$percentage_sold <- 100 * d2$crop_amount_sold / d2$harvest

	d2$seed_source <- ifelse(grepl("Cosecha", d2$source), "farmer", "")
	d2$seed_source <- paste0(d2$seed_source, ifelse(grepl("Mercado", d2$source), ";market", ""))
	d2$seed_source <- paste0(d2$seed_source, ifelse(grepl("intercambio", d2$source, TRUE), ";exchange", ""))
	d2$seed_source <- paste0(d2$seed_source, ifelse(grepl("Productor", d2$source), ";local seed producer", ""))
	d2$seed_source <- gsub("^;", "", d2$seed_source)
	d2$seed_source[d2$seed_source == ""] <- NA

	# yield of households with potato as the only crop
	i <- rowSums(!is.na(r[, paste0("P56", letters[1:9])])) == 1
	one <- data.frame(hhid = trimws(r$P03)[i], field_size = as.numeric(r$P55a)[i])
	d3 <- merge(d2[, c("hhid", "variety", "seed", "harvest")], one, by="hhid")
	d3 <- aggregate(cbind(seed, harvest) ~ hhid + field_size, data=d3, sum)
	v <- aggregate(variety ~ hhid, data=d2, \(i) paste(sort(i), collapse=";"))
	d3 <- merge(d3, v, by="hhid")
	d3$yield <- d3$harvest / d3$field_size
	d3$seed_rate <- d3$seed / d3$field_size
	d3$yield_part <- "tubers"
	d3$yield_isfresh <- TRUE

	d2 <- d2[, c("hhid", "variety", "seed_source", "harvest_seed_ratio", "crop_amount_sold", "percentage_sold")]
	d <- merge(d2, d3[, c("hhid", "variety", "field_size", "yield", "seed_rate", "yield_part", "yield_isfresh")], by=c("hhid", "variety"), all=TRUE)
	d <- merge(d1, d, by="hhid")
	d$crop <- "potato"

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
	# one record is a potato variety of a household
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$survey_year <- 2020L
	d$planting_date <- "2019"
	d$harvest_date <- "2020"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
