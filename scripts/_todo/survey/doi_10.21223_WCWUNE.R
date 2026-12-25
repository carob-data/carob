# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# age_class: age class of the respondent (years)
# buys_elsewhere: logical, does the respondent also buy native potato from other sellers?
# delivery: logical, does the respondent use home delivery?
# group_purchase: logical, does the respondent also buy for a group or community (TRUE), or only for the household (FALSE)?
# prefers_mixture: logical, does the respondent prefer mixed (TRUE) or separated (FALSE) varieties?
# price_opinion: opinion on the price of 5 PEN/kg: low, fair, intermediate, or high
# purchase_amount: amount of native potato bought at a time (kg)
# purchase_frequency: how often does the respondent buy native potato?
# purchase_reason: reasons to buy native potato
# wants_variety_names: logical, does the respondent want to know the names of the varieties?

carob_script <- function(path) {

"
Dataset for: Potato native Miskipapa market survey in 2020

The native potato varieties have been successfully marketed to consumers in Lima in 2020 who wish to support the small farmer and the conservation of biodiversity. The survey was carried out on 130 consumers of native potatoes of the Miskipapa brand from different districts of Lima.
In the exploratory surveys in 2020 women buy more native potatoes (76%) compared to men (24%). This difference may be due to the fact that they make decisions at home for food preparation.
The largest districts of native potato consumption of MiskiPapa 2020 are found in Miraflores, followed by Santiago de Surco with 23%, La Molina with 20% and San Borja with 9%.
"

	issues <- "
		This is a consumer survey: there are no fields, varieties, inputs or yields.
	"

	notes <- "
		One record for each respondent. They live in Lima and buy (or know) the native potatoes of the brand Miski Papa.
		Related surveys: 2021 (doi:10.21223/PFUUMA) and 2022 (doi:10.21223/CACKFD); the respondents can not be linked.
		Age, amount and price are the classes of the form.
		Coordinates are the centroid of the district where the respondent lives, from GADM 4.1.
		Household sizes of 2.5 (three times) and 50 are set to NA.
		Opinions on the price that do not fit one of four classes are NA.
		MISSING
		The varieties in the mixtures and their amounts.
		NOT PROCESSED
		Country and city of birth, occupation, points of sale, month of the first purchase, and open comments (some have names of people).
	"

	uri <- "doi:10.21223/WCWUNE"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP; Yanapai",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "01_Encuesta_sobre_demanda_Miskipapa_2020.xlsx"]
	r <- carobiner::read.excel(f, sheet="Encuesta_2020", na=c("", "NA"))

	d <- data.frame(
		hhid = r$Usuario,
		date = as.character(as.Date(r$Fecha)),
		age_class = gsub(" ", "", r$"2.1. Edad (años)"),
		sex = c("F"="female", "Mujer"="female", "M"="male")[r$"2.2. Género"],
		hh_size = as.numeric(r$"2.4.a. Nro. de integrantes del hogar:"),
		hh_child_18 = as.numeric(r$"2.4.b. ¿Cuántos menores de 18 años?"),
		adm3 = r$"1.1. DISTRITO:",
		other = r$'Si marcó "Otro", por favor especifique:',
		delivery = startsWith(r$"1.3.a.Punto de recojo", "E- DELIVERY"),
		purchase_frequency = c("Una vez a la semana."="weekly", "Dos veces al mes."="twice a month", "Una vez al mes."="monthly",
			"Menos de una vez al mes."="less than monthly", "Esta es mi primera vez."="first time")[r$"3.1. ¿Con qué frecuencia compra papas nativas?"],
		buys_elsewhere = r$"3.3. ¿Realiza compras de papa nativa en otro(s) sitio(s)?" == "Sí",
		purchase_reason = r$"3.4. ¿Qué le motivó a comprar papa nativa?",
		prefers_mixture = r$"3.5.a ¿Prefiere la papa nativa surtida (mezcla de variedades) o separada por variedad?" == "Mezcla de variedades.",
		purchase_amount = c("≤ 2 Kgs"="<=2", "4 - 8 Kgs"="4-8", "8 - 10 Kgs"="8-10", "> 10 Kgs"=">10")[r$"3.6.a. ¿Cuántos kilos de papa nativa surtida suele comprar en cada oportunidad?"],
		group_purchase = r$"3.6.b. ¿Suele comprar solamente para su hogar o aglutina pedidos de un grupo más amplio (comunidad/ edificio/ vecindario)?" == "Grupo/ Comunidad.",
		price_opinion = c("Bajo"="low", "Justo"="fair", "Es justo"="fair", "Me parece un precio justo"="fair", "Razonable"="fair",
			"Adecuado"="fair", "Intermedio"="intermediate", "Promedio"="intermediate", "Alto"="high",
			"Alto considerando el delivery"="high")[r$"3.8.a. ¿Considera que el precio que paga por kilo de papas nativas de AGUAPAN (S/5.00) es:"],
		wants_variety_names = r$"3.9.a ¿Le interesaría saber el nombre de algunas de las variedades?" == "Sí"
	)
	# 2.5 and 50 are not the size of a household
	d$hh_size[d$hh_size %in% c(2.5, 50)] <- NA

	# other districts are in the last question. Planicie is in La Molina
	i <- d$adm3 == "Otro:"
	d$adm3[i] <- d$other[i]
	d$other <- NULL
	d$adm3 <- carobiner::replace_values(d$adm3,
		c("Chorillos", "Jesús María", "SJL", "Surco", "Planicie", "San isidro"),
		c("Chorrillos", "Jesus Maria", "San Juan de Lurigancho", "Santiago de Surco", "La Molina", "San Isidro"), must_have=FALSE)

	# the reasons are options of the form. Reasons in the words of the respondent are not used
	reasons <- c("Sabor/"="taste", "Salud/"="health", "conservaci"="conservation", "agricul"="support of small farmers",
		"producto peruano"="Peruvian product", "de estaci"="seasonal product")
	reason <- lapply(names(reasons), function(i) ifelse(grepl(i, d$purchase_reason), reasons[[i]], NA))
	reason <- apply(do.call(cbind, reason), 1, function(i) paste(na.omit(i), collapse=";"))
	d$purchase_reason <- ifelse(reason == "", NA, reason)

	# centroids of the districts from GADM 4.1; uncertainty is the largest distance to the boundary
	geo <- data.frame(
		adm3 = c("Barranco", "Chaclacayo", "Chorrillos", "Cieneguilla", "Jesus Maria", "La Molina", "La Victoria", "Lima", "Lince", "Magdalena del Mar", "Miraflores", "Pueblo Libre", "San Borja", "San Isidro", "San Juan de Lurigancho", "San Luis", "San Miguel", "Santiago de Surco", "Surquillo"),
		latitude = c(-12.1450, -11.9911, -12.1926, -12.0730, -12.0780, -12.0896, -12.0734, -12.0560, -12.0860, -12.0958, -12.1224, -12.0769, -12.0975, -12.0975, -11.9480, -12.0716, -12.0778, -12.1244, -12.1146),
		longitude = c(-77.0202, -76.7747, -77.0132, -76.7775, -77.0470, -76.9221, -77.0177, -77.0248, -77.0368, -77.0663, -77.0258, -77.0675, -76.9958, -77.0335, -76.9771, -76.9964, -77.0953, -76.9818, -77.0106),
		geo_uncertainty = c(1500, 6600, 6000, 12300, 2000, 5900, 2500, 6900, 1600, 1500, 4200, 2000, 2300, 3000, 12800, 1700, 2700, 6100, 2200)
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_source <- "GADM 4.1"

	d$country <- "Peru"
	d$adm1 <- "Lima"
	d$adm2 <- "Lima"
	d$crop <- "potato"
	# one survey
	d$trial_id <- "1"
	d$on_farm <- FALSE
	d$is_survey <- TRUE
	d$yield <- NA_real_
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- NA_real_

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
