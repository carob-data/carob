# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# answer: (long table) answer of the respondent
# consumes: logical, does the respondent eat coloured native potato?
# consumption_frequency: how often does the respondent eat native potato?
# information_source: how did the respondent get to know native potato?
# item: (long table) item in the question
# occasion: when does the respondent eat native potato: every day (daily) and/or at social events
# preparation: how does the respondent eat native potato?
# purchase_amount: amount of native potato bought at a time (kg)
# purchase_place: where does the respondent buy native potato?
# question: (long table) subject of the question

carob_script <- function(path) {

"
Dataset for: Cuestionario sobre la percepción de los consumidores sobre las papas nativas de color en supermercados distritos San Isidro, La Molina y Miraflores en Lima.

Conocer la percepción de los consumidores sobre las papas nativas de color en supermercados distritos San Isidro, La Molina y Miraflores en Lima. Se aplicaron encuestas a los consumidores – amas de casa que acuden a los supermercados en la ciudad de Lima en el mes de Junio del 2015 a 114 consumidores.
"

	issues <- "
		This is a consumer survey: there are no fields, varieties, inputs or yields.
	"

	notes <- "
		One record for each respondent, interviewed at a supermarket in one of three districts of Lima in June 2015.
		For questions with more than one answer, the answers are separated by a semicolon.
		The answers on importance (v7), perception (v8) and agreement (v9) are in the long table (hhid, question, item, answer).
		Coordinates are the centroid of the district of the supermarket, from GADM 4.1.
		MISSING
		The varieties of native potato, and the district where the respondent lives.
		NOT PROCESSED
		Opinions on the role of one supermarket company (v11).
	"

	uri <- "doi:10.21223/P3/HTRHE9"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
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

	f <- ff[basename(ff) == "01_DataBase Percepcion de los consumidores sobre las papas nativas de color.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))

	d <- data.frame(
		hhid = r$encuestado,
		date = as.character(as.Date(r$fecha)),
		adm3 = r$distrito,
		sex = c("F"="female", "M"="male")[r$Sexo],
		age = as.numeric(r$edad),
		consumes = !is.na(r$v1conoceConsume)
	)

	# Questions with one column for each option; 1 if it applies. More than one option is possible
	d$consumption_frequency <- d$occasion <- d$purchase_amount <- d$preparation <- d$purchase_place <- d$information_source <- ""
	options <- list(
		consumption_frequency = c(v2diario="daily", v2MasDeUnaVezSemanal="more than once a week", v2UnaVezSemanal="weekly",
			v2quincenal="every two weeks", v2mensual="monthly", v2deVezEnCuando="sometimes"),
		occasion = c(v3cotidiano="daily", v3reunionesSociales="social events", v3otrasOcasiones="other"),
		purchase_amount = c(v4mesos1kg="<1", v4unKg="1", v4dosKg="2", v4masDe2kg=">2"),
		preparation = c(v5sancochados="boiled", v5fritos="fried", v5chips="chips", v5bocaditos="snacks", v5platosCotidianos="daily dishes",
			v5platosGourmet="gourmet dishes", v5otras="other"),
		purchase_place = c(v6Supermercados="supermarket", v6MercadoDeAbasto="market", v6Ferias="fair", v6Otros="other"),
		information_source = c(v10Television="television", v10Radio="radio", v10DiariosORevistas="newspaper or magazine", v10PanelesAfiches="poster",
			v10SupermercadoTiendas="shop", v10MuestrasEnEventos="event", v10AmigosOFamiliares="friends or family", v10Otros="other")
	)
	for (v in names(options)) {
		for (i in names(options[[v]])) {
			j <- !is.na(r[[i]])
			d[[v]][j] <- paste(d[[v]][j], options[[v]][[i]], sep=";")
		}
		d[[v]] <- sub("^;", "", d[[v]])
		d[[v]][d[[v]] == ""] <- NA
	}

	# "Reuniones Cotidiano" is both; some respondents have it in addition to the other two
	i <- !is.na(r$v3ReunionesCotidiano)
	d$occasion[i] <- "daily;social events"

	# questions with a score for each item
	important <- c("very important", "important", "not very important")
	agree <- c("strongly agree", "agree", "disagree", "strongly disagree", "do not know")
	items <- data.frame(
		name = c("v7Nutricion", "v7ValorCultural", "v7Precio", "v7Sabor", "v7ProducidoOrganicamente", "v7BuenoParaLaSalud", "v7ContribucionDesarrolloRural",
			"v9RespetoAlMedioAmbiente", "v9ProteccionBiodiversidad", "v9DesarrolloComunidadAndina", "v9PagarPrecioJustoAlAgricultor"),
		question = rep(c("importance when buying fresh food", "buying native potato helps"), c(7, 4)),
		item = c("nutrition", "cultural value", "price", "taste", "organic production", "health", "rural development",
			"environment", "biodiversity", "development of Andean communities", "fair price for farmers")
	)
	dlong <- lapply(1:nrow(items), function(i) {
		answers <- if (i <= 7) important else agree
		data.frame(hhid=r$encuestado, question=items$question[i], item=items$item[i], answer=answers[r[[items$name[i]]]])
	})
	dlong <- do.call(rbind, dlong)

	# perception: 1 is the first word, 3 is the opposite, and 2 is in between
	words <- list(
		v8Nutritivo = c("nutritious", "not nutritious"),
		v8ValorCultural = c("cultural value", "no cultural value"),
		v8Caro = c("expensive", "cheap"),
		v8Sabroso = c("tasty", "tasteless"),
		v8ComidaParaCampesinos = c("food for farmers", "food for city people"),
		v8Sofisticado = c("sophisticated", "common"),
		v8Saludable = c("healthy", "less healthy")
	)
	p <- lapply(names(words), function(i) {
		w <- words[[i]]
		data.frame(hhid=r$encuestado, question="perception of native potato", item=paste(w, collapse=" / "), answer=c(w[1], "in between", w[2])[r[[i]]])
	})
	dlong <- rbind(dlong, do.call(rbind, p))
	dlong <- dlong[!is.na(dlong$answer), ]

	# centroids of the districts from GADM 4.1; uncertainty is the largest distance to the boundary
	geo <- data.frame(
		adm3 = c("La Molina", "Miraflores", "San Isidro"),
		latitude = c(-12.0896, -12.1224, -12.0975),
		longitude = c(-76.9221, -77.0258, -77.0335),
		geo_uncertainty = c(5900, 4200, 3000)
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

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
