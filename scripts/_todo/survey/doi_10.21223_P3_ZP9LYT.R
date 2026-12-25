# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# hh_income_class: household income class (USD/month).
# seed_quality: seed quality class (registered, certified, selected, other).
# crop_production: harvested potatoes (kg).
# seed_production: harvested potatoes used or sold as seed (kg).
# crop_sold: harvested potatoes sold, as ware or as seed (kg).
# seed_sale_price: price received for seed potatoes that were sold (currency/kg).

carob_script <- function(path) {

"Replication data for: Demand of high quality seed in Ecuador

The use of high quality seed is one of the current strategies to increase seed and food security in the highlands of Ecuador. Unfortunately, poor information about farmers' demand of high quality seed limits the implementation of this strategy. For this reason, this study aimed to investigate the characteristics of the demand of high quality seed in the country. To do this, 150 potato producers were surveyed using the rapid market assessment in five Ecuadorian provinces: Cañar, Carchi, Chimborazo, Cotopaxi, and Tungurahua (data in \"survey_answers1\" and \"survey_answers2\" sheet). Also, 13 interviews were carried out with experts that are involved in the seed value chain (data in the sheets referring to interviews and in the report associated to this study)."

	issues <- "
	Potato area is only known for the household. It is divided over plots and varieties in proportion to the amount of seed.
	The dictionary says that the first column of each plot and variety is the area, but it has the variety name.
	The dictionary says that the amount of seed is per ha. The harvest data show that it is the amount planted.
	The planting and harvest dates are not reported.
	The sheets with interviews (Interviews.xls) are empty.
	"

	notes <- "
	Each record is one variety in one plot of a household.
	Seed and harvest are in bags of 45.45 kg. The harvest is the sum of the bags eaten, sold and kept as seed.
	Field size is the potato area of the household times the share of the seed that was planted in that plot with that variety.
	For the 61 households with one plot and one variety this is the reported area.
	Yield and seed rate were set to NA if the seed rate was above 3000 kg/ha. The reported area is probably too small.
	Coordinates are canton centroids. The elevation is that of the main potato field.
	Tenure and irrigation method are for the plot. Hazards are for the potato crop of the household.
	NOT PROCESSED
	The survey_answers2 sheet (opinions about seed quality, seed suppliers and prices).
	The reasons to choose a seed source or a variety, and variety availability.
	Income shares other than from agriculture, access to drinking water, contracts.
	"

	uri <- "doi:10.21223/P3/ZP9LYT"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP; OAGRO",
		publication = "hdl:10568/67210",
		project = "IssAndes",
		design = "Rapid market appraisal with 150 potato farmers in five provinces, May to September 2012",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;seed_rate;seed_source",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80,
		carob_effort = 6
	)

	f <- ff[basename(ff) == "Surveys.xls"]
	r <- carobiner::read.excel(f, sheet="survey_answers1", na=c("", "NA"), guess_max=200)

	# 1 is always, 4 is never
	often <- c("always", "sometimes", "rarely", "never")

	hh <- data.frame(
		hhid = as.character(r$X1),
		country = "Ecuador",
		adm1 = r$c1_provin,
		adm2 = r$c2_canton,
		location = ifelse(is.na(r$c4_comun), r$c3_parroq, r$c4_comun),
		elevation = r$c5_altura,
		survey_year = 2012L,
		crop = "potato",
		on_farm = TRUE,
		is_survey = TRUE,
		age = r$a2_edad,
		sex = c("male", "female")[r$a3_sexo + 1],
		is_head = r$a4_relaci == 1,
		civil_status = c("single", "married", "widowed", "living with partner", "divorced")[r$a5_estado],
		education = c("none", "incomplete primary", "primary", "incomplete secondary", "secondary", "incomplete college", "college", "other")[r$a6_edu],
		language = c("Spanish", "Kichwa", "Spanish;Kichwa")[r$a8_idiom],
		cooperative_member = r$a9_orga == 0,
		hh_size = as.integer(r$b1_perso),
		hh_income_class = c("<500", "500-1000", "1000-1500", "1500-2000", ">2000")[r$b4_ingreso],
		irrigated = r$c9_riego == 0,
		flood_stress = often[r$c6_inunda],
		drought_stress = often[r$c6_sequia],
		hail_damage = often[r$c6_graniz],
		potato_area = r$c8_papa
	)

	x <- expand.grid(variety_nr=1:3, plot=1:4)
	p <- lapply(1:nrow(x), \(i) {
		s <- paste0("v", x$variety_nr[i], "_parc", x$plot[i])
		data.frame(
			hhid = as.character(r$X1),
			plot_id = as.character(x$plot[i]),
			land_tenure = r[[paste0("c13_parc", x$plot[i])]],
			irrigation_method = r[[paste0("c11_parc", x$plot[i])]],
			variety = r[[paste0("d1", s)]],
			seed = r[[paste0("d2", s)]],
			seed_price = r[[paste0("d3", s)]],
			seed_source = r[[paste0("d4", s)]],
			seed_quality = r[[paste0("d6", s)]],
			food = r[[paste0("d9AC", s)]],
			ware = r[[paste0("d9C", s)]],
			seed_kept = r[[paste0("d9SP", s)]],
			seed_sold = r[[paste0("d9SV", s)]],
			seed_sale_price = r[[paste0("d11", s)]]
		)
	})
	p <- do.call(rbind, p)
	p <- p[!is.na(p$variety), ]

	# kg in a bag
	bag <- 45.45
	p$crop_production <- (p$food + p$ware + p$seed_kept + p$seed_sold) * bag
	p$seed_production <- (p$seed_kept + p$seed_sold) * bag
	p$crop_sold <- (p$ware + p$seed_sold) * bag
	p$seed_price <- p$seed_price / bag
	p$seed_sale_price <- p$seed_sale_price / bag
	p$seed_sale_price[p$seed_sale_price == 0] <- NA
	p$currency <- "USD"
	p$variety <- carobiner::fix_name(p$variety, "title")
	p$variety[p$variety == "Varias"] <- NA
	p$land_tenure <- c("owned (with certificate)", "owned (without certificate)", "rented", "given", "production agreement")[p$land_tenure]
	p$irrigation_method <- c("surface", "drip", "sprinkler", "none", "unknown")[p$irrigation_method]
	p$seed_source <- c("own farm", "other farmer", "agricultural supply store", "INIAP", "storage", "other")[p$seed_source]
	p$seed_quality <- c("registered", "certified", "selected", "other")[p$seed_quality]

	total <- aggregate(list(hh_seed=p$seed), p["hhid"], sum)
	p <- merge(p, total, by="hhid")
	d <- merge(hh, p, by="hhid")

	d$field_size <- d$potato_area * d$seed / d$hh_seed
	d$seed_rate <- d$seed * bag / d$field_size
	d$yield <- d$crop_production / d$field_size
	i <- d$seed_rate > 3000
	d$yield[i] <- NA
	d$seed_rate[i] <- NA
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$seed <- d$hh_seed <- d$potato_area <- d$food <- d$ware <- d$seed_kept <- d$seed_sold <- NULL

	# names of cantons as in GADM
	d$adm2 <- carobiner::replace_values(d$adm2, c("Alausi", "Bolivar", "Pillaro", "Pujili"), c("Alausí", "Bolívar", "Santiago de Pillaro", "Pujilí"))

	# canton centroids
	geo <- data.frame(
		adm2 = c("Alausí", "Ambato", "Bolívar", "Cañar", "Espejo", "Guamote", "Guano", "Latacunga", "Mira", "Pujilí", "Quero", "Salcedo", "Santiago de Pillaro", "Sigchos"),
		longitude = c(-78.6655, -78.7353, -77.9252, -79.1910, -77.9678, -78.6443, -78.6578, -78.5311, -78.1908, -78.8627, -78.6097, -78.5418, -78.4524, -78.8809),
		latitude = c(-2.3549, -1.2907, 0.4665, -2.4784, 0.7089, -2.0476, -1.5400, -0.8051, 0.7167, -1.0073, -1.4305, -1.0507, -1.1194, -0.6138),
		geo_uncertainty = c(49800, 26800, 17800, 49900, 29800, 28200, 23000, 35100, 35300, 37500, 13300, 34000, 16800, 38200),
		geo_from_source = FALSE,
		geo_source = "GADM 4.1"
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)

	d$planting_date <- d$harvest_date <- as.character(NA)
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
