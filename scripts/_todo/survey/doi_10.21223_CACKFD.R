# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# age_class: age class of the respondent (years)
# buys_elsewhere: logical, does the respondent also buy native potato from other sellers?
# customer_since: year of the first purchase of Miski Papa
# delivery: logical, does the respondent use home delivery?
# group_purchase: logical, does the respondent also buy for a group or community (TRUE), or only for the household (FALSE)?
# is_customer: logical, was the respondent contacted as a customer of 2022 (TRUE), or by the open form for the general public (FALSE)?
# prefers_mixture: logical, does the respondent prefer mixed (TRUE) or separated (FALSE) varieties?
# price_accepted: price that the respondent is prepared to pay for a kg of mixed native potato (PEN/kg)
# purchase_amount: amount of native potato bought at a time (kg)
# purchase_frequency: how often does the respondent buy native potato?
# purchase_reason: reasons to buy native potato
# wants_origin: logical, does the respondent want to know where the potatoes come from?
# wants_variety_names: logical, does the respondent want to know the names of the varieties?
# would_buy_sprouted: logical, would the respondent buy sprouted native potato?

carob_script <- function(path) {

"
Dataset for: Potato native Miskipapa market survey in 2022

The native potato varieties have been successfully marketed to consumers in Lima - 2022 who wish to support the small farmer and the conservation of biodiversity. 
The survey was carried out on 100 consumers of native potatoes of the Miskipapa brand from different districts of Lima. 
This dataset included information about the demand of Miskipapa Consumers by gender, Product demand analysis, Percentage of delivery and pickup method, Percentage of distribution by districts, Major districts of distributions in Lima, Number of kilos of native potatoes that consumers buy, and Frequency of purchase of native potatoes.
"

	issues <- "
		This is a consumer survey: there are no fields, varieties, inputs or yields.
		Seven respondents have no district ('other' or Callao) and no coordinates.
	"

	notes <- "
		One record for each respondent. They live in Lima and buy (or know) the native potatoes of the brand Miski Papa.
		Related surveys: 2020 (doi:10.21223/WCWUNE) and 2021 (doi:10.21223/PFUUMA); the respondents can not be linked.
		Age, amount and price are the classes of the form.
		Coordinates are the centroid of the district where the respondent lives, from GADM 4.1.
		Form 'a' was sent to customers of 2022. Form 'b' was open to the general public.
		MISSING
		The varieties in the mixtures and their amounts.
		NOT PROCESSED
		Country and city of birth, occupation, points of sale, news channels, and open comments (some have names of people).
	"

	uri <- "doi:10.21223/CACKFD"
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

	f <- ff[basename(ff) == "01_Encuesta_sobre_demanda_Miskipapa_2022.xlsx"]
	r <- carobiner::read.excel(f, sheet="Encuesta_2022", na=c("", "NA"))

	d <- data.frame(
		hhid = r$UsuarioID,
		date = as.character(as.Date(r$Fecha)),
		is_customer = r$Form == "a",
		age_class = gsub(" ", "", r$P.01),
		sex = c("Mujer"="female", "Hombre"="male")[r$P.02],
		hh_size = r$P.05,
		adm3 = r$P.06,
		customer_since = r$P.09,
		delivery = r$P.11 == "Sí",
		purchase_frequency = c("Una vez a la semana."="weekly", "Dos veces al mes."="twice a month", "Una vez al mes."="monthly",
			"Menos de una vez al mes."="less than monthly", "Nunca."="never")[r$P.16],
		group_purchase = r$P.17 == "Grupo/ Comunidad.",
		buys_elsewhere = r$P.18 == "Sí",
		purchase_amount = c("≤ 2 Kgs"="<=2", "2 - 3 Kgs."="2-3", "4 - 8 Kgs"="4-8", "8 - 10 Kgs"="8-10", "> 10 Kgs"=">10")[r$P.20],
		purchase_reason = r$P.21,
		prefers_mixture = r$P.23 == "Mezcla de variedades.",
		wants_variety_names = r$P.25 == "Sí",
		wants_origin = r$P.26 == "Sí",
		price_accepted = c("S/4.00 - S/5.00 /Kg,"="4-5", "S/5.00 - S/6.00 /Kg,"="5-6", "Más de S/6.00 /Kg,"=">6")[r$P.30],
		would_buy_sprouted = r$P.31 == "Sí",
		currency = "PEN"
	)

	d$adm3 <- carobiner::replace_values(d$adm3,
		c("Breña", "Cercado", "Chorillos", "Jesús María", "San Martín de Porres"),
		c("Brena", "Lima", "Chorrillos", "Jesus Maria", "San Martin de Porres"))
	# "Otro": other district, without a name. One respondent lives in Callao, outside the department of Lima
	d$adm3[d$adm3 %in% c("Otro.", "CALLAO")] <- NA

	# the reasons are options of the form. Reasons in the words of the respondent are not used
	reasons <- c("Sabor/"="taste", "Salud/"="health", "conservaci"="conservation", "agricul"="support of small farmers",
		"producto peruano"="Peruvian product", "de estaci"="seasonal product")
	reason <- lapply(names(reasons), function(i) ifelse(grepl(i, d$purchase_reason), reasons[[i]], NA))
	reason <- apply(do.call(cbind, reason), 1, function(i) paste(na.omit(i), collapse=";"))
	d$purchase_reason <- ifelse(reason == "", NA, reason)

	# centroids of the districts from GADM 4.1; uncertainty is the largest distance to the boundary
	geo <- data.frame(
		adm3 = c("Barranco", "Brena", "Chaclacayo", "Chorrillos", "Jesus Maria", "La Molina", "La Victoria", "Lima", "Lince", "Lurigancho", "Miraflores", "Pachacamac", "Pueblo Libre", "San Borja", "San Juan de Lurigancho", "San Juan de Miraflores", "San Martin de Porres", "San Miguel", "Santiago de Surco", "Surquillo", "Villa El Salvador"),
		latitude = c(-12.1450, -12.0591, -11.9911, -12.1926, -12.0780, -12.0896, -12.0734, -12.0560, -12.0860, -11.9486, -12.1224, -12.1500, -12.0769, -12.0975, -11.9480, -12.1670, -11.9868, -12.0778, -12.1244, -12.1146, -12.2172),
		longitude = c(-77.0202, -77.0500, -76.7747, -77.0132, -77.0470, -76.9221, -77.0177, -77.0248, -77.0368, -76.7635, -77.0258, -76.7913, -77.0675, -76.9958, -76.9771, -76.9712, -77.0989, -77.0953, -76.9818, -77.0106, -76.9491),
		geo_uncertainty = c(1500, 1400, 6600, 6000, 2000, 5900, 2500, 6900, 1600, 23300, 4200, 14700, 2000, 2300, 12800, 6100, 8300, 2700, 6100, 2200, 5000)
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
