# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# yield_loss: potato yield that is lost by late blight if no fungicides are used, as estimated by the farmer (% of the yield without late blight).
# fungicide_start: when the farmer starts to spray against late blight; separated by ";" if more than one was mentioned.
# fungicide_times_range: number of fungicide applications in the growing season, as a class (1-5, 6-10, 11-15, 16-20 or >20).

## NEW VALUES
# fungicide_product: propineb, benalaxyl, fentin acetate
# insecticide_product: methamidophos
# season: early (potatoes planted early, that is before the main rainy season)

carob_script <- function(path) {

"
Farmers' perception on late blight in Peruvian highlands - Ulcumayo (Junin, Peru)

A questionnaire with 25 questions, many with multiple answers, was used in the village of Ulcumayo (Junin) in the Central Peruvian highlands to learn more about the perceptions of farmers regarding potato production with particular emphasis on management practices for the disease late blight (LB), caused by the oomycete, Phytophthora infestans.
"

issues <- "
	Yield is in bags of 70 kg; the paper says per ha, but that gives an impossible median of 1400 kg/ha.
	The area unit of the bags must be checked with the authors before yield can be computed.
	Hualco has two latitudes (10.960 S and 10.987 S) with the same longitude and elevation.
"

notes <- "
	One record per household; variety has all varieties, the one with the largest area first.
	long has the fungicide use in the wet and in the early season; the key is hhid.
	Interviews were from November 2016 to June 2017 (paper); the date of each interview is not given.
	disease, pest_species and stress are what the farmer mentioned as the main constraints of the crop.
	Trade names were translated to active ingredients with the register of SENASA (Peru).
	Products of unknown composition are 'unknown'; insecticides that were mentioned as fungicide are in insecticide_product.
	The latitude of Quishuar (10 degrees, 0 minutes, 4 records) is wrong; the centroid of the district is used.
	Early season: 18 households did not mention fungicides and are not in long for that season.
	MISSING: planting and harvest dates, areas, plant density and fertilizer are not in the data.
	NOT PROCESSED
	Potyield and Lbyield (70 kg bags): the area unit is not clear; yield_loss is computed from these.
	Doses (tablespoons per 20 L): the volume sprayed per ha is not given.
	Perceived causes of late blight, sources of advice, and varieties perceived as susceptible or resistant.
"

	uri <- "doi:10.21223/ZGHXVU"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = "doi:10.3389/fsufs.2022.873490",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield_loss",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 70
	)

	f <- ff[basename(ff) == "01_Data_survey_Ulcumayo.xlsx"]
	r <- carobiner::read.excel(f, sheet="Database Ulcumayo", col_types="text")
	# the last row only has a name
	r <- r[!is.na(r$Data), ]

	d <- data.frame(
		hhid = r$Data,
		country = "Peru",
		adm1 = "Junín",
		adm2 = "Junín",
		adm3 = "Ulcumayo",
		location = carobiner::fix_name(trimws(r$Place), "title"),
		elevation = as.numeric(r$Altitude),
		on_farm = TRUE,
		is_survey = TRUE,
		survey_year = 2016L,
		age = as.numeric(r$Age),
		farmer_gender = tolower(r$Gender),
		education = c(Primary="primary", Highschool="secondary", "Without studies"="none")[r[["Education level"]]],
		crop = "potato",
		# dictionary: difference between Potyield and Lbyield; the values are a percentage of Potyield
		yield_loss = 100 * (as.numeric(r$Potyield) - as.numeric(r$Lbyield)) / as.numeric(r$Potyield)
	)
	# one sample per district
	d$trial_id <- "Ulcumayo"

	# coordinates of the village; e.g. S10°46'03.1" with several types of quotes, and sometimes a decimal comma
	lat <- gsub(",", ".", gsub("[^0-9.,]+", " ", r$Latitude))
	lon <- gsub(",", ".", gsub("[^0-9.,]+", " ", r$Longitude))
	pat <- "^ ([0-9]+) ([0-9]+) ([0-9.]+).*$"
	d$latitude <- round(carobiner::dms_to_dd(as.numeric(sub(pat, "\\1", lat)), as.numeric(sub(pat, "\\2", lat)), as.numeric(sub(pat, "\\3", lat)), hem="S"), 5)
	d$longitude <- round(carobiner::dms_to_dd(as.numeric(sub(pat, "\\1", lon)), as.numeric(sub(pat, "\\2", lon)), as.numeric(sub(pat, "\\3", lon)), hem="W"), 5)
	# the latitude of Quishuar is about 100 km too far north: centroid of the district
	i <- d$location == "Quishuar"
	d$latitude[i] <- -10.9124
	d$longitude[i] <- -75.7108
	d$geo_from_source <- !i
	d$geo_uncertainty <- ifelse(i, 17800, 1000)
	d$geo_source <- ifelse(i, "https://github.com/juaneladio/peru-geojson", NA)

	# all varieties, in order of area
	v <- r[, c("Cv1", "Cv2", "Cv3", "Cv4", "Cv5", "Cv6", "CV7")]
	d$variety <- apply(v, 1, \(i) paste(carobiner::fix_name(i[!is.na(i)], "title"), collapse=";"))

	# The answers have a number for each option; that number is used because a few are in the wrong column.
	con <- r[, c("LB", "APW", "BS", "EB", "F", "PTM", "PFB", "TR", "PLM", "CW", "Othr1")]
	con <- apply(con, 1, \(i) trimws(i[!is.na(i)]), simplify=FALSE)
	dis <- c("1"="potato late blight", "3"="black scurf", "4"="early blight", "8"="tuber rot")
	pest <- c("2"="Andean potato weevil", "6"="potato tuber moth", "7"="flea beetle", "9"="leafminer", "10"="cutworm")
	d$disease <- sapply(con, \(i) paste(dis[names(dis) %in% i], collapse=";"))
	d$pest_species <- sapply(con, \(i) paste(pest[names(pest) %in% i], collapse=";"))
	d$stress <- paste0(ifelse(d$disease == "", "", "disease;"), ifelse(d$pest_species == "", "", "pests;"),
		ifelse(sapply(con, \(i) "5" %in% i), "frost;", ""), ifelse(sapply(con, \(i) "11" %in% i), "other;", ""))
	d$stress <- gsub(";$", "", d$stress)
	d$disease[d$disease == ""] <- NA
	d$pest_species[d$pest_species == ""] <- NA
	d$stress[d$stress == ""] <- NA

	begin <- r[, c("PD", "Eme", "30d", "Rainy", "Rain/sun", "Nspot", "NeighLB", "Others3")]
	when <- c("1"="planting", "2"="emergence", "3"="20-30 days after planting", "4"="rainy days", "5"="days with rain and sun",
		"6"="first symptoms", "7"="late blight in neighbouring fields", "8"="other")
	d$fungicide_start <- apply(begin, 1, \(i) paste(when[names(when) %in% i], collapse=";"))
	d$fungicide_start[d$fungicide_start == ""] <- NA
	d$fungicide_used <- TRUE

	## fungicides by season
	times <- c("1"="1-5", "2"="6-10", "3"="11-15", "4"="16-20", "5"=">20")
	d1 <- data.frame(hhid=d$hhid, season="wet", fungicide_interval=as.integer(r$FfreqHS), fungicide_times_range=times[r$NFS])
	d2 <- data.frame(hhid=d$hhid, season="early", fungicide_interval=as.integer(r$FfreqES), fungicide_times_range=times[r$NFEachS])
	dlong <- rbind(d1, d2)

	p1 <- r[, c("FHS1", "FHS2", "FHS3", "FHS4", "FHS5")]
	p2 <- r[, c("FES1", "FES2", "FES3", "FES4")]
	p <- rbind(data.frame(hhid=d$hhid, season="wet", product=unlist(p1)), data.frame(hhid=d$hhid, season="early", product=unlist(p2)))
	p <- p[!is.na(p$product), ]
	p$product <- trimws(p$product)

	# Active ingredients from the register of SENASA (https://www.senasa.gob.pe/senasa/descargasarchivos/jer/SUB_SEC_NOR/ANEXO%201.PDF),
	# and from https://repositorio.upeu.edu.pe/bitstreams/2acc4e31-c32d-4382-950a-a5686cf2ee3d/download (Attack, Zampro).
	# Well-known products of international companies (e.g. Antracol, Acrobat, Infinito, Ridomil) are not checked.
	fung <- c(
		ANTRACOL="propineb", DITHANE="mancozeb", EVITHANE="mancozeb", EVITANE="mancozeb", MANCOZIL="mancozeb", MANZATE="mancozeb",
		MANZATHE="mancozeb", MANCOZEB="mancozeb", TITAN="mancozeb", ATTACK="cymoxanil;mancozeb", CURZATE="cymoxanil;mancozeb",
		CURZATHE="cymoxanil;mancozeb", "CURTINE V"="cymoxanil;mancozeb", "CURTINE-V"="cymoxanil;mancozeb", CORAZA="cymoxanil;mancozeb",
		CIMOXANIL="cymoxanil", FITORAZ="cymoxanil;propineb", ACROBAT="dimethomorph;mancozeb", INFINITO="fluopicolide;propamocarb hydrochloride",
		RIDOMIL="metalaxyl;mancozeb", GALBEN="benalaxyl;mancozeb", "GALBEN 73"="benalaxyl;mancozeb", ZAMPRO="ametoctradin;dimethomorph",
		CUPRAVIT="copper oxychloride", TIMOREX="tea tree oil", BRESTAN="fentin acetate", PRESTAN="fentin acetate")
	ins <- c(TIFON="chlorpyrifos", MACHAZO="cypermethrin", SHERPA="cypermethrin", CYPERKLIN="cypermethrin", FURADAN="carbofuran",
		STERMIN="methamidophos", TAMARON="methamidophos", CICLON="dimethoate", REGEN="fipronil")
	# foliar fertilizers, stickers and bleach
	other <- c("FOLIAR", "UREA", "BAYFOLAN", "NITRO FOLLAGE", "POTASIO GRANULADO", "VITAL WUXAL", "VITAL BULZAT", "GOMA", "LEGIA")
	p <- p[!(p$product %in% other), ]
	p$fungicide_product <- fung[p$product]
	p$insecticide_product <- ins[p$product]
	p$fungicide_product[is.na(p$fungicide_product) & is.na(p$insecticide_product)] <- "unknown"

	pf <- aggregate(fungicide_product ~ hhid + season, p, \(i) paste(sort(unique(unlist(strsplit(i, ";")))), collapse=";"))
	pi <- aggregate(insecticide_product ~ hhid + season, p, \(i) paste(sort(unique(i)), collapse=";"))
	dlong <- merge(dlong, pf, by=c("hhid", "season"), all.x=TRUE)
	dlong <- merge(dlong, pi, by=c("hhid", "season"), all.x=TRUE)
	# 18 households have no fungicide use in the early season
	dlong <- dlong[!is.na(dlong$fungicide_interval), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
