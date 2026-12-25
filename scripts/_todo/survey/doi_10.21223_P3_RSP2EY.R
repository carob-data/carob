# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cooperative_member: logical, is the respondent a member of an association?
# crop_amount_consumed: kg of the harvest used for home consumption
# crop_amount_seed: kg of the harvest kept as seed
# crop_amount_lost: kg of the harvest that had another use

carob_script <- function(path) {

"
Dataset for: Metodología Participativa Seguimiento y Evaluación Participativa (SEP), Papa Criolla Colombia, 2008.

La metodología SEP, es una herramienta de gestión de proyectos que se aplica con el fin de contribuir a fortalecer a las organizaciones de base. Por sus características es altamente participativa, ya que permite que los beneficiarios en los distintos niveles –desde el nivel directivo hasta el de base- participen en el seguimiento y evaluación de un proyecto idea o emprendimiento colectivo. En el presente estudio el grupo objetivo del proyecto Agricultura Sostenible y Competitiva está conformado por las siguientes dos asociaciones: Asociación de Agricultores de Granada (ASOAGRA) y la Asociación Criolla Oro de Sibaté, quienes a su vez implementarán la Metodología Participativa SEP durante el proceso de implementación del proyecto, en el año 2008.
"

	issues <- "
		Household 33 has 40 ha of potato and 509 t; all others have 7 ha or less.
	"

	notes <- "
		One record for each household. Papa criolla is yellow diploid potato (Solanum tuberosum group Phureja). The variety is not given.
		Harvest is of 2007, asked in July 2008. The mean yield by municipality is the same as in the report (table 28).
		Households 2, 9 and 29 did not grow a crop in 2007 and are removed. Household 18 had pea only.
		Household 28 also had 'Papa Unica' (200 t). The area is not known, so there is no yield.
		For households 10, 11, 12, 21 and 34 the amounts consumed and sold were switched in question 10. They are corrected with question 11 (sales).
		For household 32 the amounts in the two questions do not agree. The amount sold is from question 11; the amount consumed is NA.
		Coordinates are of the town of the municipality. They match the municipalities of GADM 4.1.
		Livestock numbers are in the long table (hhid, animal, heads).
		MISSING
		Planting and harvest dates, and inputs.
		NOT PROCESSED
		Names of the other crops of a household (no area or harvest).
		Questions on associations, monitoring and evaluation, participation and trust; household expenses, housing and equipment.
		Age, sex and education of other household members.
	"

	uri <- "doi:10.21223/P3/RSP2EY"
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
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 60
	)

	f <- ff[basename(ff) == "01_DataBase  SEP Colombia - Papa Criolla.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA", "."))
	# there are empty rows at the end
	r <- r[!is.na(r$N_Enc), ]

	# household member 01 is the respondent
	d <- data.frame(
		hhid = as.character(r$N_Enc),
		date = as.character(as.Date(r$FecApl)),
		adm2 = carobiner::fix_name(r$"3Municipio", "title"),
		location = carobiner::fix_name(r$"4Vereda", "title"),
		hh_size = r$"7NroMiembros",
		sex = c("male", "female")[r$"8Sexo_01"],
		age = r$"8Edad_01",
		# codes 8 and 9 are not explained
		occupation = c("farmer", "livestock farmer", "trader", "artisan", "housekeeping", "student", "other")[r$"8Ocupacion_01"],
		education = c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "higher incomplete", "higher")[r$"8Educacion_01"],
		cooperative_member = r$"15AsocPert" == 1,
		cropland_used = as.numeric(r$"9AreaTotal"),
		crop = c("PAPA CRIOLLA"="potato", "ARVEJA"="pea")[r$"9Cultivo1"],
		variety = c("PAPA CRIOLLA"="Criolla")[r$"9Cultivo1"],
		field_size = as.numeric(r$"10AreaCult1"),
		harvest = as.numeric(r$"10CantCos1"),
		crop_amount_consumed = as.numeric(r$"10Consumo1"),
		crop_amount_sold = as.numeric(r$"10Venta1"),
		crop_amount_seed = as.numeric(r$"10Semilla1"),
		crop_amount_lost = as.numeric(r$"10Otro1"),
		crop_price = as.numeric(r$"11Precio(Peso/kg)"),
		sold = as.numeric(r$"11CantKg")
	)
	d <- d[!is.na(d$crop), ]
	d$location <- carobiner::replace_values(d$location, "Alto Chako", "Alto Charco")

	# the only crop of household 18, on 1 ha
	i <- d$crop == "pea"
	d$field_size[i] <- d$cropland_used[i]

	# amounts consumed and sold are switched
	i <- which(d$crop_amount_consumed == d$sold)
	d$crop_amount_consumed[i] <- d$crop_amount_sold[i]
	d$crop_amount_sold[i] <- d$sold[i]
	i <- d$hhid == "32"
	d$crop_amount_consumed[i] <- NA
	d$crop_amount_sold[i] <- d$sold[i]
	d$sold <- NULL

	# second potato crop of household 28. The harvest (kg) is in the column with the area
	x <- d[d$hhid == "28", ]
	x$variety <- "Unica"
	x$field_size <- x$harvest <- x$crop_amount_seed <- NA
	x$crop_amount_consumed <- NA
	x$crop_amount_sold <- 200000
	x$crop_price <- 800
	d <- rbind(d, x)

	d$yield <- d$harvest / d$field_size
	d$harvest <- NULL
	d$harvest_date <- "2007"
	d$currency <- ifelse(is.na(d$crop_price), NA, "COP")
	d$yield_part <- ifelse(d$crop == "potato", "tubers", NA)
	d$yield_isfresh <- ifelse(d$crop == "potato", TRUE, NA)
	d$yield_moisture <- NA_real_

	geo <- data.frame(
		adm2 = c("Granada", "Sibate"),
		latitude = c(4.5186, 4.4914),
		longitude = c(-74.3514, -74.2606),
		# largest distance to the boundary of the municipality
		geo_uncertainty = c(8200, 12800)
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$country <- "Colombia"
	d$adm1 <- "Cundinamarca"

	# one survey
	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# livestock
	animals <- c("AC"="poultry", "Ove"="sheep", "Cer"="pig", "CMB"="horse", "Va"="cattle")
	dlong <- lapply(names(animals), function(i) data.frame(
		hhid = as.character(r$N_Enc),
		animal = animals[[i]],
		heads = as.numeric(r[[paste0("46", i, "Cuanto")]])
	))
	dlong <- do.call(rbind, dlong)
	dlong <- dlong[which(dlong$heads > 0 & dlong$hhid %in% d$hhid), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
