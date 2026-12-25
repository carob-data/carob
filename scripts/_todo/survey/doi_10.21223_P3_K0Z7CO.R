# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cooperative_member: logical, is the respondent a member of an organization?
# crop_amount_consumed: kg of the harvest used for home consumption
# crop_amount_seed: kg of the harvest kept as seed
# crop_amount_lost: kg of the harvest that had another use (gifts, animal feed, lost)
# crop_income_share: % of the household income that comes from selling native potato
# project_participant: logical, is the household in the target group of the project (TRUE) or in the control group (FALSE)?
# variety_group: native or commercial (improved) potato varieties

## NEW VALUES
# crop: ulluco (melloco), oca, mashua (Andean tuber crops), medicinal herbs

carob_script <- function(path) {

"
Dataset for: Metodología del Enfoque Participativo de Cadenas Productivas (EPCP) en Ecuador: Caso Papas Nativas, 2009.

El presente estudio de base de la metodología del Enfoque Participativo de Cadenas Productivas (EPCP) es implementada por la Fundación Marco en el cultivo de papa nativa. El ámbito de la intervención fue ejecutado en Ecuador, en las comunidades de El Belén, Labranza y San Isidro en la parroquia Sicalpa, cantón Colta, provincia de Chimborazo. La población objetivo fueron los productores que conforman las tres comunidades El Belén (17), Labranza (36) y San Isidro (36) y como grupo control otra comunidad Culluctus (50) que no forma parte del proyecto del EPCP. El objetivo del presente estudio es describir e ilustrar la situación inicial de la población objetivo involucrado en la implementación de la metodología “Enfoque Productivo de Cadenas Productivas” que se viene implementando en diferentes Comunidades productores de papa nativa en el Ecuador.
"

	issues <- "
		Potato areas in the source are seed (kg) / 360, not measured areas, and often do not fit in the plot.
		The kg by plot and crop is not explained; it is used as the seed planted.
		Plot areas were converted to ha by the authors from local units, not always in the same way.
		Three prices are very low (0.01 to 0.04 USD/kg; households 3024, 3026 and 9013).
	"

	notes <- "
		One record for each crop or potato variety in a plot, for the season before the interview (February to April 2009).
		Harvest is known for each potato variety of a household, not for each plot.
		Yield is only computed for varieties that were alone in their plot(s): harvest / area of these plots.
		Yield is NA for varieties that shared a plot, because the area of each variety is not known.
		The yields in the report (1.6 t/ha native, 1.1 t/ha improved) use the area computed from seed. They are too low and are not used.
		The amounts sold, consumed, etc. are for the household and variety. They are given for the first plot of that variety only.
		Five harvested varieties are not in the plot table (or have another name there) and are not used.
		Five other names were changed to the spelling in the plot table.
		Price is the mean of the sales of a variety, weighted by quantity.
		All communities are in the parish Sicalpa, canton Colta. The cantons 'Canton' and 'Riobamba' (one record each) are errors.
		The coordinates are of the canton, not of the communities.
		Livestock numbers are in the long table (hhid, animal, heads).
		MISSING
		The costs of production of native potato (question 18) are in another file that is not in the dataset.
		NOT PROCESSED
		Problems in production and marketing; buyers and markets; training and information.
		Questions on organizations, trust and collective action; household expenses, housing and equipment.
		Age, sex and education of other household members.
	"

	uri <- "doi:10.21223/P3/K0Z7CO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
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

	f <- ff[basename(ff) == "01_DataBase Caso Papa Nativa - EPCP Ecuador.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))

	# households. Household member 01 is the respondent
	d1 <- data.frame(
		hhid = as.character(r$NroEnc),
		date = as.character(as.Date(r$FecApl, "%d%m%Y")),
		adm3 = r$"4Parroquia",
		location = carobiner::fix_name(r$"5Comunidad", "title"),
		hh_size = r$"7NroMiembros",
		sex = c("male", "female")[r$"8Sexo_01"],
		age = r$"8Edad_01",
		occupation = c("farmer", "livestock farmer", "trader", "artisan", "housekeeping", "student", "other")[r$"8Ocupacion_01"],
		education = c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "higher incomplete", "higher")[r$"8Educacion_01"],
		farmland = r$"9EAreaHa",
		cropland_used = r$"10EAreaHa",
		cropland_fallow = r$"11EAreaHa",
		cooperative_member = r$"25PertOrg" == 1,
		crop_income_share = r$"40VentaPorc"
	)
	# Culluctus is the control group
	d1$project_participant <- d1$location != "Culluctus"

	# up to 8 plots with up to 4 crops (or potato varieties) each
	d2 <- lapply(1:8, function(plot) {
		p <- lapply(1:4, function(i) {
			v <- paste0("13Cult0", i, c("Papa_0", "_0", "Kg_0"), plot)
			data.frame(
				hhid = as.character(r$NroEnc),
				plot_id = as.character(plot),
				variety_group = c("PC"="commercial", "PN"="native")[r[[v[1]]]],
				name = r[[v[2]]],
				# the column does not exist if there are no values
				seed = if (is.null(r[[v[3]]])) NA else as.numeric(r[[v[3]]]),
				field_size = r[[paste0("13SupCult01Ha_0", plot)]],
				land_tenure = c("own", "rented", "shared")[r[[paste0("13LoteProp_0", plot)]]],
				irrigated = r[[paste0("13Riego_0", plot)]] == 1
			)
		})
		do.call(rbind, p)
	})
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$name), ]

	crops <- c("Alfalfa"="lucerne", "Avena"="oats", "Cebada"="barley", "Cebolla"="onion", "Haba"="faba bean",
		"Hierbas medicinales"="medicinal herbs", "Hortalizas"="vegetable", "Maiz"="maize", "Mashua"="mashua",
		"Melloco"="ulluco", "Oca"="oca", "Pastos"="pasture", "Potrero"="pasture", "Quinua"="quinoa",
		"Trigo"="wheat", "Zanahoria"="carrot")
	d2$crop <- ifelse(is.na(d2$variety_group), crops[d2$name], "potato")
	d2$variety <- ifelse(d2$crop == "potato", d2$name, NA)
	d2$name <- NULL

	# harvest and use of native (14) and commercial (17) potato varieties
	harvest <- function(q, i) {
		v <- paste0(q, c("Variedad", "Cantidad", "Consumo", "Venta", "Semilla", "Otro"), "_0", i)
		x <- data.frame(hhid=as.character(r$NroEnc), r[v])
		names(x)[-1] <- c("variety", "harvest", "crop_amount_consumed", "crop_amount_sold", "crop_amount_seed", "crop_amount_lost")
		x[!is.na(x$variety), ]
	}
	n14 <- sum(startsWith(names(r), "14Variedad_"))
	n17 <- sum(startsWith(names(r), "17Variedad_"))
	d3 <- do.call(rbind, c(lapply(1:n14, function(i) harvest("14", i)), lapply(1:n17, function(i) harvest("17", i))))
	# use the spelling of the plot table
	d3$variety <- carobiner::replace_values(d3$variety,
		c("Nortña", "Fayre", "Ubilla", "Pargate negro"),
		c("Norteña", "Faire", "Uvilla", "Pargate negra"))
	i <- d3$hhid == "3032" & d3$variety == "Santa isabel"
	d3$variety[i] <- "Santa isabela"

	# prices (USD/kg)
	n20 <- sum(startsWith(names(r), "20Variedad_"))
	d4 <- lapply(1:n20, function(i) data.frame(
		hhid = as.character(r$NroEnc),
		variety = r[[paste0("20Variedad_0", i)]],
		kg = as.numeric(r[[paste0("20Cantidad_0", i)]]),
		crop_price = as.numeric(r[[paste0("20precio_0", i)]])
	))
	d4 <- do.call(rbind, d4)
	d4 <- d4[which(d4$kg > 0 & d4$crop_price > 0), ]
	d4$value <- d4$kg * d4$crop_price
	d4 <- aggregate(d4[c("kg", "value")], d4[c("hhid", "variety")], sum)
	d4$crop_price <- round(d4$value / d4$kg, 3)
	d3 <- merge(d3, d4[c("hhid", "variety", "crop_price")], by=c("hhid", "variety"), all.x=TRUE)

	# number of crops in a plot
	d2$ncrops <- ave(rep(1, nrow(d2)), d2$hhid, d2$plot_id, FUN=sum)
	d2$seed_rate <- ifelse(d2$ncrops == 1, d2$seed / d2$field_size, NA)
	d2 <- d2[order(d2$hhid, d2$plot_id), ]

	# total area of each potato variety, if it is alone in all its plots
	d5 <- d2[d2$crop == "potato", ]
	d5 <- aggregate(cbind(field_size, ncrops) ~ hhid + variety, data=d5, FUN=function(i) c(sum=sum(i), max=max(i)))
	d5 <- data.frame(hhid=d5$hhid, variety=d5$variety, area=d5$field_size[, "sum"], alone=d5$ncrops[, "max"] == 1)
	d3 <- merge(d3, d5, by=c("hhid", "variety"), all.x=TRUE)
	d3$yield <- ifelse(d3$alone, d3$harvest / d3$area, NA)

	d2 <- merge(d2, d3, by=c("hhid", "variety"), all.x=TRUE)
	d2 <- d2[order(d2$hhid, d2$plot_id), ]
	# amounts are for all plots of the variety, so use them only once
	i <- d2$crop == "potato" & duplicated(d2[c("hhid", "variety")])
	d2[i, c("crop_amount_consumed", "crop_amount_sold", "crop_amount_seed", "crop_amount_lost")] <- NA
	d2$seed <- d2$ncrops <- d2$harvest <- d2$area <- d2$alone <- NULL
	d2$currency <- ifelse(is.na(d2$crop_price), NA, "USD")

	d <- merge(d1, d2, by="hhid")

	d$country <- "Ecuador"
	d$adm1 <- "Chimborazo"
	d$adm2 <- "Colta"
	d$latitude <- -1.7333
	d$longitude <- -78.7667
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"

	# one survey
	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_part <- ifelse(d$crop == "potato", "tubers", NA)
	d$yield_isfresh <- ifelse(d$crop == "potato", TRUE, NA)
	d$yield_moisture <- NA_real_

	# livestock
	animals <- c("Aves"="poultry", "Ove"="sheep", "Cerd"="pig", "Caba"="horse", "Vacas"="cattle", "Cuyes"="guinea pig")
	dlong <- lapply(names(animals), function(i) data.frame(
		hhid = as.character(r$NroEnc),
		animal = animals[[i]],
		heads = r[[paste0("52", i, "Cuan")]]
	))
	dlong <- do.call(rbind, dlong)
	dlong <- dlong[!is.na(dlong$heads), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
