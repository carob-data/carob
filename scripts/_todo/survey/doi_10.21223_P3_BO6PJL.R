# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# household_group: "target" (members of the associations that joined the project) or "control"
# crop_area: area planted with the crop by the household (ha)
# crop_amount_consumed: amount of the harvest eaten by the household (kg)
# crop_amount_seed: amount of the harvest kept as seed (kg)
# crop_amount_rations: amount of the harvest used for rations ("raciones") (kg)
# crop_amount_other: amount of the harvest with another use (kg)
# grade: market grade of the potatoes that were sold; first, second, third or seed (in long)
# heads: number of animals owned by the household (in long)

## NEW VALUES
# crop: oca; Oxalis tuberosa
# crop: ulluco; Ullucus tuberosus (melloco)
# animal: equine; horses, donkeys and mules, counted together
# animal: rabbit;guinea pig; counted together

carob_script <- function(path) {

"
Estudio de Base de Metodologías Participativas: “Seguimiento y Evaluación Participativa - SEP” Caso CONPAPA- Ecuador, 2009.

El presente estudio de base de la metodología Seguimiento y Evaluación Participativo (SEP) implementada por el Consorcio de Productores de Papa de la Región Central del Ecuador (CONPAPA), y da cuenta del valor inicial de los principales indicadores de alcances e impactos que se promueve con la aplicación de la metodología antes citada. CONPAPA implementa la metodología del SEP en dos proyectos que viene ejecutando en dos provincias del Ecuador, Bolívar y Tungurahua. El primero de ellos es el Proyecto 'Sistema de multiplicación de semillas de la Asociación San Francisco de Rumipampa' ejecutado en el cantón San Miguel de la provincia de Bolívar. El segundo es el Proyecto 'Producción y Comercialización de la Papa en la Asociación Señor de la Justicia de la localidad Shaushi', implementado en el cantón Quero de la provincia de Tungurahua. El número de agricultores (familias) encuestadas del Grupo Objetivo fueron de la comunidad de San Fco. de Rumipampa (30), Shaushi (26) y del Grupo Control de la comunidad de Cochabamba.
"

issues <- "
	Harvests of maize, pea and faba bean may be green cobs or pods; the state is not reported and many yields are high.
	Household 2009 sold 11250 kg of potato, but 1125 kg in the table by variety; probably a typing error, kept as reported.
	The source of the canton coordinates is not recorded; the parishes and communities could not be located.
"

notes <- "
	There are 82 households (56 target, 26 control), as in the bundled report (04_EB SEP CONPAPA Ecuador_vf.pdf).
	A record in d is a crop grown by a household in the year before the interview (2008); harvest_date is that year.
	Units (ha, kg) are from the questionnaire. Mean potato area, harvest and price agree with the report (tables 77 to 84).
	long has potato sales by variety and grade (linked with hhid and crop) and the number of animals (linked with hhid).
	variety has all potato varieties that were sold; area and harvest are not reported by variety.
	crop_price for potato is the mean price of grades 1 to 3, weighted by the amount sold.
	age, sex, education and occupation are those of the head of the household.
	Interview dates had day and month swapped; they are 7 to 10 July 2009, as the report says July 2009.
	The canton of one household in San Francisco de Rumipampa was Ambato; changed to San Miguel.
	Potato of household 9001 was removed: no area or harvest, and not listed among the crops grown.
	Coordinates are towns of the cantons, with an estimated uncertainty of 20 km.
	Yield is NA for 7 crops without a harvest amount.
	Yield set to NA: 5 with an area below 0.005 ha (2 to 30 m2).
	Yield set to NA: 2 too low (17 kg/ha; wheat, barley).
	Yield set to NA: 11 too high for a dry crop (maize or pea above 10 t/ha, faba bean above 6.5 t/ha).
	NOT PROCESSED
	Harvested amounts of crops other than potato (yield and crop_area are given).
	Household expenses, assets, tools and other members of the household.
	Associations, trust, participation, and opinions about potato production and quality.
"

	uri <- "doi:10.21223/P3/BO6PJL"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = "Alianza Cambio Andino",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;crop_price",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "01_Database SEP CONPAPA Ecuador.xlsx"]
	r <- carobiner::read.excel(f, sheet="Data")

	# household members; relation, sex and age are in columns 8Relacion_01 to 8Relacion_13, etc.
	sex <- sapply(1:13, \(i) as.numeric(r[[sprintf("8Sexo_%02d", i)]]))
	age <- sapply(1:13, \(i) as.numeric(r[[sprintf("8Edad_%02d", i)]]))

	d1 <- data.frame(
		hhid = as.character(r$NroEnc),
		country = "Ecuador",
		adm1 = c(Bolivar="Bolívar", Tungurahua="Tungurahua")[r[["2Provinvia"]]],
		adm2 = carobiner::fix_name(r[["3Canton"]], "title"),
		adm3 = c("San Pablo"="San Pablo", "La magdalena"="La Magdalena", "Juan Benigno"="Juan Benigno Vela", "La matriz"="La Matriz")[r[["4Parroquia"]]],
		location = c("San Fco. de Rumipampa"="San Francisco de Rumipampa", "Cochabamba"="Cochabamba", "San luis"="San Luis", "Shaushi"="Shaushi")[r[["5Comunidad"]]],
		# July is written as the day (e.g. 07-Oct-09 is 10 July)
		interview_date = c("07-Jul-09"="2009-07-07", "07-Aug-09"="2009-07-08", "07-Sep-09"="2009-07-09", "07-Oct-09"="2009-07-10")[r$FecApl],
		survey_year = 2009L,
		household_group = c(Objetivo="target", Control="control")[r$Grupo],
		# the first member is always the head of the household
		sex = c("male", "female")[sex[, 1]],
		age = age[, 1],
		education = c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "higher incomplete", "higher")[as.numeric(r[["8Educacion_01"]])],
		occupation = c("farmer", "livestock keeper", "trader", "artisan", "homemaker", "student", "other")[as.numeric(r[["8Ocupacion_01"]])],
		hh_size = as.numeric(r[["7NroMiembros"]]),
		hh_adult_men = rowSums(sex == 1 & age >= 18, na.rm=TRUE),
		hh_adult_women = rowSums(sex == 2 & age >= 18, na.rm=TRUE),
		hh_child_18 = rowSums(age < 18, na.rm=TRUE),
		electricity = r[["41alumb"]] == 1,
		water_source = c("piped", "well", "river or spring", "own spring")[as.numeric(r[["40agua"]])],
		sanitation = c("sewer", "septic tank", "toilet without septic tank", "latrine", "river or canal", "none")[as.numeric(r[["42Higuiene"]])],
		# planted with crops in 2008, without pastures
		cropland_used = as.numeric(r[["9AreaTotal"]])
	)
	d1$adm2[d1$location == "San Francisco de Rumipampa"] <- "San Miguel"

	geo <- data.frame(
		adm2 = c("Ambato", "Chimbo", "Quero", "San Miguel"),
		latitude = c(-1.2491, -1.6828, -1.3792, -1.7089),
		longitude = c(-78.6168, -79.0261, -78.6064, -79.0431),
		geo_from_source = FALSE,
		geo_uncertainty = 20000,
		geo_source = "source not recorded"
	)
	d1 <- merge(d1, geo, by="adm2", all.x=TRUE)

	# crops 1 to 6. The use of the harvest is only given for potato (crop 1)
	d2 <- lapply(1:6, \(i) data.frame(
		hhid = as.character(r$NroEnc),
		name = tolower(r[[paste0("10Cultivo0", i)]]),
		crop_area = as.numeric(r[[paste0("10Area0", i)]]),
		harvest = as.numeric(r[[paste0("10CantCosec0", i)]])
	))
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$name), ]
	# "Papa" is preprinted on the form; this household did not grow it
	d2 <- d2[!(d2$hhid == "9001" & d2$name == "papa"), ]

	crops <- c("papa"="potato", "maiz"="maize", "maiz morocho"="maize", "morocho"="maize", "trigo"="wheat", "trico"="wheat", "cebada"="barley",
		"arveja"="pea", "arvejas"="pea", "haba"="faba bean", "habas"="faba bean", "lenteja"="lentil", "chocho"="tarwi", "zanahoria"="carrot",
		"cebolla"="onion", "col"="cabbage", "coliflor"="cauliflower", "lechuga"="lettuce", "melloco"="ulluco", "oca"="oca")
	d2$crop <- crops[d2$name]

	parts <- c("potato"="tubers", "ulluco"="tubers", "oca"="tubers", "maize"="grain", "wheat"="grain", "barley"="grain", "pea"="seed",
		"faba bean"="seed", "lentil"="seed", "tarwi"="seed", "carrot"="roots", "onion"="bulbs", "cabbage"="leaves", "cauliflower"="flowers", "lettuce"="leaves")
	d2$yield_part <- parts[d2$crop]
	d2$yield <- d2$harvest / d2$crop_area
	d2$yield_isfresh <- TRUE

	# plots of 2 to 30 m2
	d2$yield[d2$crop_area < 0.005] <- NA
	# impossible yields; too low, or too high for dry grain
	d2$yield[which(d2$yield < 100)] <- NA
	d2$yield[which(d2$crop %in% c("maize", "pea") & d2$yield > 10000)] <- NA
	d2$yield[which(d2$crop == "faba bean" & d2$yield > 6500)] <- NA

	d3 <- data.frame(
		hhid = as.character(r$NroEnc),
		crop = "potato",
		crop_amount_consumed = as.numeric(r[["10Consumo01"]]),
		crop_amount_sold = as.numeric(r[["10Venta01"]]),
		crop_amount_seed = as.numeric(r[["10Semilla01"]]),
		crop_amount_rations = as.numeric(r[["10Raciones01"]]),
		crop_amount_other = as.numeric(r[["10Otro01"]])
	)
	d2 <- merge(d2, d3, by=c("hhid", "crop"), all.x=TRUE)
	# the uses add up to the harvest, so that an empty cell is zero
	uses <- c("crop_amount_consumed", "crop_amount_sold", "crop_amount_seed", "crop_amount_rations", "crop_amount_other")
	d2[uses][is.na(d2[uses]) & d2$crop == "potato" & !is.na(d2$harvest)] <- 0
	d2$percentage_sold <- 100 * d2$crop_amount_sold / d2$harvest

	# potato sales; up to four varieties and four grades. The names of the columns are not consistent
	grades <- data.frame(
		grade = c("first", "second", "third", "seed"),
		amount = c("Cat1CantV", "Cat2CantV", "Cat3CantV", "SemillaCantV"),
		price = c("Cat01Precio", "Cat2Precio", "Cat3Precio", "SemillaPrecio"),
		market = c("Cat01Mercados", "Cat2Mercados", "Cat3Mercados", "SemillaMercados")
	)
	k <- merge(data.frame(v = paste0("11Var0", 1:4)), grades)
	sales <- lapply(1:nrow(k), \(i) data.frame(
		hhid = as.character(r$NroEnc),
		crop = "potato",
		variety = r[[k$v[i]]],
		grade = k$grade[i],
		crop_amount_sold = as.numeric(r[[paste0(k$v[i], k$amount[i])]]),
		crop_price = as.numeric(r[[paste0(k$v[i], k$price[i])]]),
		market_name = tolower(r[[paste0(k$v[i], k$market[i])]])
	))
	sales <- do.call(rbind, sales)
	sales <- sales[!is.na(sales$crop_amount_sold), ]
	sales$variety <- gsub("Super chola", "Superchola", sales$variety)
	sales$currency <- "USD"
	markets <- c("conpapa"="CONPAPA", "mercado quero"="Quero", "mercado de ambato"="Ambato", "mercado san pablo"="San Pablo", "mercado de chimbo"="Chimbo",
		"mercado de riobamba"="Riobamba", "mercado de guaranda"="Guaranda", "mercado guaranda"="Guaranda", "mercado guaranday"="Guaranda",
		"mercado san miguel"="San Miguel", "mercado cuenca"="Cuenca", "mercado local"="local market", "en la misma chacra"="farm gate")
	sales$market_name <- markets[sales$market_name]

	v <- aggregate(sales["variety"], sales[c("hhid", "crop")], \(i) paste(sort(unique(i)), collapse=";"))
	w <- sales[!is.na(sales$crop_price) & sales$grade != "seed", ]
	w$value <- w$crop_price * w$crop_amount_sold
	w <- aggregate(w[c("value", "crop_amount_sold")], w[c("hhid", "crop")], sum)
	w <- data.frame(w[c("hhid", "crop")], crop_price = w$value / w$crop_amount_sold, currency = "USD")
	d2 <- merge(d2, v, by=c("hhid", "crop"), all.x=TRUE)
	d2 <- merge(d2, w, by=c("hhid", "crop"), all.x=TRUE)
	d2$variety[grepl("morocho", d2$name)] <- "morocho"
	d2$name <- d2$harvest <- NULL

	d <- merge(d1, d2, by="hhid")
	d <- d[order(d$hhid), ]
	# a trial is a community
	d$trial_id <- d$location
	d$harvest_date <- "2008"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# "no" (2) is zero animals
	animals <- c(a="poultry", b="sheep", c="pig", d="equine", e="cattle", f="rabbit;guinea pig")
	herd <- lapply(names(animals), \(i) data.frame(
		hhid = as.character(r$NroEnc),
		animal = animals[[i]],
		heads = ifelse(r[[paste0("46", i)]] == 2, 0, as.numeric(r[[paste0("46", i, "Cuant")]]))
	))
	long <- carobiner::bindr(sales, do.call(rbind, herd))

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
