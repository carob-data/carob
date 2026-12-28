# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weed_family: botanical family of the weed species

## NEW VALUES
# crop: ylang-ylang (Cananga odorata), sugar apple (Annona squamosa), litsea (Litsea glutinosa)

carob_script <- function(path) {

"
Weed survey in different cropping systems in Mayotte island (2019-2020)

Study of weed communities composition and abundance in different cropping systems (tubers, orchards, pastures, food crops) of the Mayotte island. 2019-2020. Abundance scale notation 1-9. This dataset covers 476 plant surveys for 164 weed species.
"

issues <- "
	Coordinates are for the villages, not for the fields
"

notes <- "
	82 fields were visited up to six times; plot_id identifies the field
	40 surveys of mixed home gardens (\"jardin mahorais\") are removed because the main crop is not known
	Fields with several crops have the first one in crop and the others in intercrops
	Two villages are named Miréréni; the fields are matched to them by their rainfall zone
	hhid is the farm number in the source; names of places and people in that column are not used
	One survey (MAY-MAR-420) has no weeds and no records in the long table
	NOT PROCESSED: rainfall zone, cropping system, visit period, climate
"

	uri <- "doi:10.18167/DVN1/VUFFWE"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIRAD",
		publication = NA,
		project = "Amatrop",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "MAY-MAR-2020-DIV-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Floristique")

	# Facteurs has the surveys in columns and the variables in rows
	r <- data.frame(t(r1[,-1]))
	colnames(r) <- trimws(r1[[1]])
	r3 <- carobiner::read.excel(f, sheet="Mayotte 2019 2020", col_names=FALSE)

	# mid-class cover (%) of the abundance scores 1 to 9 (Méta Données)
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)

	crops <- c("agrumes"="citrus", "ail"="garlic", "ambrevade"="pigeon pea", "embrevade"="pigeon pea", "ananas"="pineapple", "aubergine"="eggplant", "avocat"="avocado", "banane"="banana", "bananier"="banana", "basilic"="basil", "brachiaria"="brachiaria", "bredes mamaftan"="vegetable", "canne"="sugarcane", "canne fourragère"="forage crop", "chou"="cabbage", "choux"="cabbage", "citron"="lemon", "coco"="coconut", "cocotier"="coconut", "concombre"="cucumber", "courge"="pumpkin", "courgette"="zucchini", "cucurbitacée"="vegetable", "curcubitacée"="vegetable", "curcuma"="turmeric", "curcumin"="turmeric", "fourrage"="forage crop", "gingembre"="ginger", "goyaver"="guava", "goyavier"="guava", "grenade"="pomegranate", "ipomoea batatas"="sweetpotato", "jachère"="none", "jardin mahorais"="unknown", "laitue"="lettuce", "listea"="litsea", "maïs"="maize", "maïs ou sorgho"="cereal", "manguier"="mango", "manioc"="cassava", "oignon"="onion", "orange"="orange", "oranger"="orange", "papaye"="papaya", "papayer"="papaya", "pastèque"="watermelon", "patate douce"="sweetpotato", "piment"="chili pepper", "pomme cannelle"="sugar apple", "riz"="rice", "salade"="lettuce", "taro"="taro", "tarot"="taro", "terrain nu"="none", "tomate"="tomato", "vanille"="vanilla", "ylang"="ylang-ylang")

	# list of crops in each field: remove remarks, singular, split
	x <- tolower(r$Culture_origine)
	x <- gsub("\\(mulch\\)|\\(dépôt d'herbe\\)|\\(bientôt replantées\\)|\\(inondée\\)|, avant gingembre|coupée?|qq |un peu |[?()]", "", x)
	x <- gsub("oranger manioc", "oranger,manioc", x)
	x <- gsub("(bananier|papayer?|tomate|curcubitacée|patate|douce|canne|fourragère)s", "\\1", x)
	x <- strsplit(gsub(", et | et |\\+", ",", x), ",")
	x <- lapply(x, \(i) unique(unname(crops[trimws(i)])))
	stopifnot(!anyNA(unlist(x)))

	places <- c(Dembeni="Dembéni", Dzoumogne="Dzoumogné", Mstamboro="Mtsamboro", Nymabadao="Nyambadao", Tsarano="Tsararano", Vahibe="Vahibé")
	i <- r$Lieu %in% names(places)
	r$Lieu[i] <- places[r$Lieu[i]]

	d <- data.frame(
		trial_id = colnames(r1)[-1],
		plot_id = r$Parcelle,
		hhid = ifelse(grepl("^[0-9.]+$", r$Agriculteur), sub("\\.0$", "", r$Agriculteur), NA),
		country = "Mayotte",
		location = r$Lieu,
		date = as.character(as.Date(as.numeric(r$Date), origin="1899-12-30")),
		season = c(SS="dry", SP="wet")[r$Saison],
		crop = sapply(x, \(i) i[1]),
		intercrops = sapply(x, \(i) paste(i[-1], collapse=";")),
		land_use = c(arboriculture="orchard", prairie="pasture", maraichage="vegetables", vivrier="food crops", ananas="pineapple", tubercule="root and tuber crops", jachere="fallow")[r$Type_culture],
		flooded = grepl("inond", r$Culture_origine),
		weed_cover = cover[as.numeric(r$Enherbement)],
		irrigated = FALSE,
		irrigation_method = "none",
		stress = "weeds",
		on_farm = !(r$Agriculteur %in% c("Station", "Lycée agricole")),
		is_survey = TRUE
	)
	d$intercrops[d$intercrops == ""] <- NA
	d$intercropped <- !is.na(d$intercrops)
	d$location[d$location == "Miréréni"] <- ifelse(r$Zone[d$location == "Miréréni"] == "Pluvieuse", "Miréréni (Tsingoni)", "Miréréni (Chirongui)")

	# mixed home gardens
	d <- d[d$crop != "unknown", ]

	geo <- data.frame(
		location = c("Acoua", "Bambo-Ouest", "Bouyouni", "Coconi", "Combani", "Dapani", "Dembéni", "Dzoumogné", "Hajangua", "Hamjago", "Iloni", "Kahani", "Kani-Kéli", "Kwalé", "Malamani", "Miréréni (Chirongui)", "Miréréni (Tsingoni)", "Moinatrindri", "Mronabéja", "Mtsamboro", "Nyambadao", "Ouangani", "Poroani", "Tsararano", "Tsimkoura", "Tsingoni", "Vahibé"),
		latitude = c(-12.7225, -12.9243, -12.7377, -12.8343, -12.7903, -12.9714, -12.8461, -12.7163, -12.8661, -12.6890, -12.8450, -12.8237, -12.9569, -12.7975, -12.9192, -12.9071, -12.7872, -12.8932, -12.9794, -12.6998, -12.8895, -12.8464, -12.8925, -12.8355, -12.9370, -12.7872, -12.7906),
		longitude = c(45.0564, 45.0899, 45.1389, 45.1355, 45.1331, 45.1608, 45.1775, 45.1163, 45.1986, 45.0758, 45.1906, 45.1296, 45.1056, 45.1881, 45.1550, 45.1530, 45.1028, 45.0920, 45.1239, 45.0689, 45.2013, 45.1361, 45.1417, 45.1713, 45.1365, 45.1028, 45.1781),
		geo_uncertainty = 2000,
		geo_source = "GeoNames / Wikipedia (village center)",
		geo_from_source = FALSE
	)
	# center of the commune
	geo$geo_uncertainty[geo$location == "Miréréni (Tsingoni)"] <- 5000
	d <- merge(d, geo, by="location", all.x=TRUE)

	score <- as.matrix(r2[,-1])
	i <- which(score > 0, arr.ind=TRUE)
	long <- data.frame(
		trial_id = colnames(score)[i[,2]],
		code = trimws(r2[[1]][i[,1]]),
		weed_species_cover = cover[score[i]]
	)
	long <- long[long$trial_id %in% d$trial_id, ]

	# name, family and code of the species
	i <- which(r3[[3]] %in% r2[[1]])
	spp <- data.frame(
		code = r3[[3]][i],
		weed_species = sub("^(\\S+ \\S+( (var\\.|subsp\\.) \\S+)?).*$", "\\1", trimws(r3[[1]][i])),
		weed_family = trimws(r3[[2]][i])
	)
	long <- merge(long, spp, by="code", all.x=TRUE)
	long$code <- NULL

	# use the accepted names
	long$weed_species <- gsub(" sp[0-9]*$", " sp.", long$weed_species)
	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
