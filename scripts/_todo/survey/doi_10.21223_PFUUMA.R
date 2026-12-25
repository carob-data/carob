# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# age_class: age class of the respondent (years)
# buys_elsewhere: logical, does the respondent also buy native potato from other sellers?
# customer_since: year of the first purchase of Miski Papa
# delivery: logical, does the respondent use home delivery?
# group_purchase: logical, does the respondent also buy for a group or community (TRUE), or only for the household (FALSE)?
# prefers_mixture: logical, does the respondent prefer mixed (TRUE) or separated (FALSE) varieties?
# price_accepted: price that the respondent is prepared to pay for a kg of mixed native potato (PEN/kg)
# purchase_amount: amount of native potato bought at a time (kg)
# purchase_frequency: how often does the respondent buy native potato?
# purchase_reason: reasons to buy native potato
# wants_origin: logical, does the respondent want to know where the potatoes come from?
# wants_variety_names: logical, does the respondent want to know the names of the varieties?

carob_script <- function(path) {

"
Dataset for: Potato native Miskipapa market survey in 2021

The native potato varieties have been successfully marketed to consumers in Lima in 2021 who wish to support the small farmer and the conservation of biodiversity.  
The survey was carried out on 93 consumers of native potatoes of the Miskipapa brand from different districts of Lima. This dataset included information about the demand of Miskipapa Consumers by gender, Product demand analysis, Percentage of delivery and pickup method, Percentage of distribution by districts,  Major districts of distributions in Lima, Number of kilos of native potatoes that consumers buy, and Frequency of purchase of native potatoes.
"

	issues <- "
		This is a consumer survey: there are no fields, varieties, inputs or yields.
	"

	notes <- "
		One record for each respondent. They live in Lima and buy (or know) the native potatoes of the brand Miski Papa.
		Related surveys: 2020 (doi:10.21223/WCWUNE) and 2022 (doi:10.21223/CACKFD); the respondents can not be linked.
		Age, amount and price are the classes of the form.
		Coordinates are the centroid of the district where the respondent lives, from GADM 4.1.
		MISSING
		The varieties in the mixtures and their amounts.
		NOT PROCESSED
		Country and city of birth, occupation, points of sale, news channels, and open comments (some have names of people).
	"

	uri <- "doi:10.21223/PFUUMA"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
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

	f <- ff[basename(ff) == "01_Encuesta_sobre_demanda_Miskipapa_2021.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))

	d <- data.frame(
		hhid = as.character(r$Numeracion),
		date = as.character(as.Date(r$"Marca temporal")),
		age_class = gsub(" ", "", r$Edad),
		sex = c("F"="female", "M"="male")[r$"Género"],
		hh_size = as.numeric(r$"Nro. de integrantes del hogar"),
		hh_child_18 = as.numeric(r$"¿Cuántos menores de 18 años?"),
		adm3 = r$"DISTRITO de residencia",
		customer_since = c("2018"="2018", "2019"="2019", "2020"="2020", "2021"="2021", "Antes del 2018"="before 2018")[r$"¿Desde cuándo?"],
		delivery = r$"¿Dónde/ cómo suele recibir @miski.papa?" == "C - Delivery",
		purchase_frequency = c("Una vez a la semana."="weekly", "Dos veces al mes."="twice a month", "Una vez al mes."="monthly",
			"Menos de una vez al mes."="less than monthly", "Nunca."="never")[r$"¿Con qué frecuencia suele comprar papas nativas?"],
		group_purchase = r$"Fomentamos el comercio directo y las compras grupales para beneficio de los productores y de los consumidores. ¿Suele comprar solamente para su hogar o aglutina pedidos de un grupo más amplio (comunidad/ edificio/ vecindario)?" == "Grupo/ Comunidad.",
		buys_elsewhere = r$"¿Realiza compras de papa nativa en otro(s) sitio(s)?" == "Sí",
		purchase_amount = c("≤ 2 Kgs"="<=2", "La malla de 2kg"="<=2", "2-4 kilos"="2-4", "4 - 8 Kgs"="4-8", "8 - 10 Kgs"="8-10",
			"> 10 Kgs"=">10")[r$"¿Cuántos kilos de papa nativa surtida suele comprar en cada oportunidad?"],
		purchase_reason = r$"¿Qué le motiva a comprar MISKI PAPA? (Puede marcar más de una opción).",
		prefers_mixture = r$"¿Prefiere la papa nativa surtida (mezcla de variedades) o separada por variedad?" == "Mezcla de variedades.",
		wants_variety_names = r$"¿Le interesaría saber el nombre de las variedades papas nativas que consume?" == "Sí",
		wants_origin = r$"¿Le interesaría saber más acerca de la procedencia de las papas que Ud. adquiere y de los agricultores que producen MISKI PAPA?" == "Sí",
		price_accepted = c("3 soles/kg"="3", "S/4.00 - S/5.00 /Kg"="4-5", "S/5.00 /Kg"="5", "Más de S/5.00 /Kg"=">5")[r$"El objetivo de MISKI PAPA es que el dinero regrese al campo en un esquema de comercio justo. ¿Cuánto está dispuesto a pagar por un kilo de papas nativas en mezcla?"],
		currency = "PEN"
	)

	d$adm3 <- carobiner::replace_values(d$adm3,
		c("Breña", "Cercado", "Jesús María", "Lurín", "San Martín de Porres"),
		c("Brena", "Lima", "Jesus Maria", "Lurin", "San Martin de Porres"))

	# the reasons are options of the form. Reasons in the words of the respondent are not used
	reasons <- c("Sabor/"="taste", "Salud/"="health", "conservaci"="conservation", "agricul"="support of small farmers",
		"producto peruano"="Peruvian product", "de estaci"="seasonal product")
	reason <- lapply(names(reasons), function(i) ifelse(grepl(i, d$purchase_reason), reasons[[i]], NA))
	reason <- apply(do.call(cbind, reason), 1, function(i) paste(na.omit(i), collapse=";"))
	d$purchase_reason <- ifelse(reason == "", NA, reason)

	# centroids of the districts from GADM 4.1; uncertainty is the largest distance to the boundary
	geo <- data.frame(
		adm3 = c("Ate", "Barranco", "Brena", "Chaclacayo", "Jesus Maria", "La Molina", "La Victoria", "Lima", "Lince", "Los Olivos", "Lurin", "Magdalena del Mar", "Miraflores", "Pueblo Libre", "San Borja", "San Isidro", "San Luis", "San Martin de Porres", "San Miguel", "Santiago de Surco", "Surquillo"),
		latitude = c(-12.0380, -12.1450, -12.0591, -11.9911, -12.0780, -12.0896, -12.0734, -12.0560, -12.0860, -11.9628, -12.2364, -12.0958, -12.1224, -12.0769, -12.0975, -12.0975, -12.0716, -11.9868, -12.0778, -12.1244, -12.1146),
		longitude = c(-76.8965, -77.0202, -77.0500, -76.7747, -77.0470, -76.9221, -77.0177, -77.0248, -77.0368, -77.0738, -76.7822, -77.0663, -77.0258, -77.0675, -76.9958, -77.0335, -76.9964, -77.0989, -77.0953, -76.9818, -77.0106),
		geo_uncertainty = c(12500, 1500, 1400, 6600, 2000, 5900, 2500, 6900, 1600, 5600, 20900, 1500, 4200, 2000, 2300, 3000, 1700, 8300, 2700, 6100, 2200)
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
