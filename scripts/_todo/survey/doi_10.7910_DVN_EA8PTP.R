# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# yield_loss: crop loss reported by the farmer (kg/ha)
# loss_reason: reason for the crop loss, as reported

carob_script <- function(path) {

"
Land use, livelihoods and rice variety diversity in irrigated and rainfed ecosystems in the Philippines

Conducted a nationwide survey to collect yield loss in 19 provinces across the major rice-producing provinces in the Philippines
"

	issues <- "
	The years are from the project details; the metadata of doi:10.7910/DVN/26291 (same survey) has 2002-2003.
	The yield of household 47 is not known because there is no weight per cavan.
	Some reasons for loss could not be matched with a stress (e.g. \"water\", \"SARS\", \"poor seeds\").
"

	notes <- "
	The same survey as doi:10.7910/DVN/26291, but with the errors in the crop areas of that dataset corrected.
	One record per parcel and season, for parcels with rice.
	Yield is the harvest in cavans times the weight of a cavan reported by the farmer.
	A missing cavan weight is replaced by the mean weight for the same household.
	A harvest of 0 with a reported loss is a yield of 0. Three harvests of 0 without a loss are NA.
	Crop areas larger than the parcel are replaced by the parcel area; most are 1 ha for all parcels in two villages.
	Two yields above 14 t/ha are NA (household 41, dry; household 27, wet, 0.04 ha).
	The names of villages 17 and 18 are switched in the codebook, as the names in doi:10.7910/DVN/26291 show.
	Household 688 is in Nabag-o, as in doi:10.7910/DVN/26291, and not in Katidtuan.
	Seed source, rate and price are by household for hybrid and other seed, and not by season or parcel.
	Seed rate and price are NA if the household had more than one source for that type of seed.
	Coordinates are centroids of the villages. Uncertainty is the distance to the farthest point of the village.
	NOT PROCESSED
	Crops other than rice (35 records), because it is not known if amounts are in kg, cavans or pesos.
	Other household members, and income by source.
	Seed quality.
"

	uri <- "doi:10.7910/DVN/EA8PTP"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = "multi-stage random sample of municipalities, two villages per municipality",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		related_to = "overlaps:doi_10.7910_DVN_26291",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_completion = 85
	)

	na <- c("", ".", "NA", "-99")
	r1 <- carobiner::read.excel(ff[basename(ff) == "Landholdings.xls"], col_types="text", na=na)
	r2 <- carobiner::read.excel(ff[basename(ff) == "member's information.xls"], col_types="text", na=na)
	r3 <- carobiner::read.excel(ff[basename(ff) == "Source of seeds.xls"], col_types="text", na=na)
	r4 <- carobiner::read.excel(ff[basename(ff) == "total land area.xls"], col_types="text", na=na)

	r1$parcel <- stats::ave(as.integer(r1$recno), r1$recno, FUN=seq_along)
	r1$vil[r1$recno == "688"] <- "34"

	## one record per parcel and season
	v <- c("cparea", "crop", "wsvar", "wsvartyp", "prod", "loss", "kgcav", "reason")
	wet <- r1[c("cparea1", "crop1", "wsvar", "wsvartyp", "prod1", "loss1", "kgcav1", "reason1")]
	dry <- r1[c("cparea2", "crop2", "dsvar", "dsvartyp", "prod2", "loss2", "kgcav2", "reason2")]
	names(wet) <- names(dry) <- v
	s <- rbind(
		data.frame(r1[c("recno", "parcel", "vil", "parea", "elev", "tencode", "irrcode", "sorsirr")], season="wet", harvest_date="2003", wet),
		data.frame(r1[c("recno", "parcel", "vil", "parea", "elev", "tencode", "irrcode", "sorsirr")], season="dry", harvest_date="2004", dry)
	)
	s <- s[s$crop %in% "RICE", ]

	irrigation <- tolower(s$sorsirr)
	d <- data.frame(
		hhid = s$recno,
		field_id = as.character(s$parcel),
		vil = as.integer(s$vil),
		season = s$season,
		harvest_date = s$harvest_date,
		field_size = as.numeric(s$parea),
		cropland_used = as.numeric(s$cparea),
		landscape_position = c("upland", "medium land", "lowland", "rolling")[as.integer(s$elev)],
		land_tenure = c("owned", "certificate of land transfer", "share tenant", "leasehold", "mortgaged in")[as.integer(s$tencode)],
		irrigated = s$irrcode != "4",
		irrigation_source = c("canal", "unknown", "canal", "none")[as.integer(s$irrcode)],
		irrigation_lifting = c("gravity", "motorized pump", "gravity", NA)[as.integer(s$irrcode)],
		name = toupper(gsub(" +", " ", s$wsvar)),
		variety_type = c("hybrid", "modern", "traditional")[as.integer(s$wsvartyp)],
		production = as.numeric(s$prod),
		loss = as.numeric(s$loss),
		kg_cavan = as.numeric(s$kgcav),
		loss_reason = tolower(gsub(" +", " ", s$reason))
	)
	sources <- c("deep ?well|tube ?well|stw"="groundwater", "creek"="stream", "river|ilog"="river", 
		"spring"="spring", "\\bdam\\b"="dam", "sfr|swip|small farm reservoir"="small reservoir")
	for (p in names(sources)) {
		d$irrigation_source[d$irrigated & grepl(p, irrigation)] <- sources[p]
	}

	## yield
	d$kg_cavan[d$kg_cavan == 0] <- NA
	d$kg_cavan <- ifelse(is.na(d$kg_cavan), stats::ave(d$kg_cavan, d$hhid, FUN=\(i) mean(i, na.rm=TRUE)), d$kg_cavan)
	d$kg_cavan[is.nan(d$kg_cavan)] <- NA
	d$cropland_used <- pmin(d$cropland_used, d$field_size)
	d$production[d$production == 0 & d$loss == 0] <- NA
	d$yield <- d$production * d$kg_cavan / d$cropland_used
	d$yield[d$yield > 14000] <- NA
	d$yield_loss <- d$loss * d$kg_cavan / d$cropland_used
	
	## reasons for loss
	x <- d$loss_reason
	x[x %in% c("0", "na", "missing", "no reason", "no problem", "normal", "still normal", "good weather", "no much problem")] <- NA
	d$loss_reason <- x
	x[grepl("no effect", x)] <- NA
	match_all <- function(terms) {
		m <- sapply(names(terms), \(p) ifelse(grepl(p, x), terms[p], NA))
		m <- apply(m, 1, \(i) paste(unique(stats::na.omit(i)), collapse=";"))
		ifelse(m == "", NA, m)
	}
	d$pest_species <- match_all(c("stem ?bo|semborer|stenborer|\\bsb\\b"="stem borer", "b[al]+c?a?k +bug"="rice black bug",
		"ri?ce? ?bug|riebug|atangya|dangaw"="rice bug", "snail"="golden apple snail", "army ?worm|harabas"="armyworm",
		"glh"="green leafhopper", "bph|ulmog"="brown planthopper", "leaf fl?ol?der"="rice leaffolder", "cricket"="cricket",
		"\\brat[sd]?\\b|rodent"="rodents", "bird"="birds"))
	d$disease <- match_all(c("tungro"="rice tungro", "blb|leaf blight"="bacterial leaf blight", "blast"="blast", 
		"neck ?rot"="neck blast", "sheath blight"="sheath blight", "brown spot"="brown spot"))
	stress <- match_all(c(
		"in[sd]u[fis]+ ?(wa|wt|ir)|isuff wa|drought|lack of water|no water|no rain|(fert|inputs) (and|&) water|delayed supply of water"="drought",
		"flood|submerg|subm"="flood", "too ?much (water|rain|heavy)|heavy|\\brain|waterlog"="excess water", 
		"typhoon|wind"="wind", "cold"="cold", "heat"="heat", "weather"="weather-related", "weed"="weeds", 
		"\\brat[sd]?\\b|rodent"="rodents", "bird"="birds", "chi[c]?ken"="farm animals", "shading"="shadow",
		"insect|pest|hopper|alibangbang|waya|sapa?t2|nguso|tagustos|hanep|corn borer|beetle"="pests",
		"fungus|leaf spot|yellow spot|disease"="disease", "zinc d"="zinc deficiency",
		"lack (of |f )?(fert|input)|insuff (water and )?(fert|input)|water/no fert|infertile|poor soil"="nutrient deficiency",
		"acid"="soil acidity", "saline"="soil salinity", "iron tox"="soil toxicity"))
	stress <- cbind(stress, ifelse(is.na(gsub("rodents|birds|;", "", d$pest_species)) | gsub("rodents|birds|;", "", d$pest_species) == "", NA, "pests"),
		ifelse(is.na(d$disease), NA, "disease"))
	stress <- apply(stress, 1, \(i) paste(unique(unlist(strsplit(stats::na.omit(i), ";"))), collapse=";"))
	d$stress <- ifelse(stress == "", NA, stress)

	## standardized variety names
	x <- gsub("^NSIC ?(RC)?|^PSBRC", "RC", d$name)
	rc <- grepl("^RC ?[0-9]+", x) & grepl("^(PSB|NSIC)", d$name)
	number <- as.integer(gsub("^RC ?([0-9]+).*", "\\1", x[rc]))
	hybrid <- ifelse(grepl("^RC ?[0-9]+H", x[rc]), "H", "")
	d$variety <- d$name
	d$variety[rc] <- paste0(ifelse(number <= 102, "PSB Rc", "NSIC Rc"), number, hybrid)
	d$variety <- gsub("^RC ?", "Rc", d$variety)
	d$variety <- gsub("^(RED|SEL|MASIPAG|MATATAG|MAGILAS|SUPER) ?([0-9]+)$", "\\1 \\2", d$variety)
	i <- grepl("^[A-Z][A-Z][A-Z]", d$variety) & !rc
	d$variety[i] <- gsub("\\b([A-Z])([A-Z]*)", "\\1\\L\\2", d$variety[i], perl=TRUE)
	varieties <- c("PSBRC28/82"="PSB Rc28;PSB Rc82", "DINORADO/RC 18"="Dinorado;PSB Rc18", "DINURADO"="Dinorado", "UPLRI7"="UPL Ri7", 
		"SL8"="SL-8H", "CARGILL-CXRH105"="CXRH105", "IR55 - RC55"="IR55", "RINANTE"="Renante", "BINLADEN"="Bin Laden", "C64/RC4"="C4", 
		"SKK"="SKK", "GIFFS20"="GIFFS20", "HYBRID"=NA, "MIX VARIETY"=NA, "GLUTINOUS"="Malagkit", "DUSTIVE"="Dustive")
	i <- d$name %in% names(varieties)
	d$variety[i] <- unname(varieties[d$name[i]])
	other <- c("MESTIZO2"="Mestizo 2", "MESTIZO 3"="Mestizo 3", "MESTIZO$"="Mestizo", "BURDAGOL"="Burdagol", "MAYAPA"="Mayapa", "ANGELICA"="Angelica")
	for (p in names(other)) {
		d$variety_alt[grepl(p, d$name)] <- other[p]
	}

	## seed
	ds <- data.frame(
		hhid = r3$recno,
		hybrid = r3$seedtyp == "1",
		seed_source = c("dealer", "government", "research institute", NA, "seed grower", "cooperative", "other farmer", "own", "other")[as.integer(r3$source)],
		seed_rate = as.numeric(r3$kgha),
		seed_price = as.numeric(r3$prikg)
	)
	ds <- unique(ds[!is.na(ds$hybrid), ])
	ds <- stats::aggregate(ds[c("seed_source", "seed_rate", "seed_price")], ds[c("hhid", "hybrid")], 
		\(i) if (length(i) == 1) i else if (is.character(i)) paste(sort(unique(i)), collapse=";") else NA)
	d$hybrid <- d$variety_type %in% "hybrid"
	d <- merge(d, ds, by=c("hhid", "hybrid"), all.x=TRUE)

	## household
	i <- r2$relhead == "1"
	dh <- data.frame(
		hhid = r2$recno[i],
		is_head = TRUE,
		sex = c("male", "female")[as.integer(r2$sex[i])],
		age = as.numeric(r2$age[i]),
		education_years = as.numeric(r2$educ[i]),
		hh_size = as.integer(r2$hhsize[i])
	)
	d <- merge(d, dh, by="hhid", all.x=TRUE)
	dl <- data.frame(
		hhid = r4$recno,
		cropland = as.numeric(r4$tcarea),
		cropland_owned = as.numeric(r4$owned),
		cropland_rentedin = as.numeric(r4$leasin),
		cropland_rentedout = as.numeric(r4$rentout)
	)
	dl[is.na(dl)] <- 0
	d <- merge(d, dl, by="hhid", all.x=TRUE)

	## centroids of the villages
	places <- data.frame(
		adm1 = rep(c("Ilocos Norte", "Pangasinan", "Isabela", "Nueva Vizcaya", "Nueva Ecija", "Bulacan", "Camarines Sur", "Albay", "Oriental Mindoro", "Palawan", "Capiz", "Iloilo", "Antique", "Bohol", "Leyte", "Zamboanga del Sur", "Bukidnon", "North Cotabato", "Davao del Sur"), each=2),
		adm2 = rep(c("Banna", "Infanta", "Cauayan", "Solano", "Zaragoza", "San Ildefonso", "Nabua", "Camalig", "Naujan", "Brooke's Point", "Dumarao", "Balasan", "Sibalom", "San Miguel", "Palo", "Mahayag", "Valencia", "Kabacan", "Bansalan"), each=2),
		location = c("Bugasi", "Tabtabagan", "Nayom", "Bamban", "Alinam", "San Francisco", "Wacal", "Roxas", "Valeriana", "Santo Rosario Old", "Telapatio", "Umpucan", "Paloyon", "Santa Lucia", "Libod", "Tumpa", "Sampaguita", "Pinagsabangan", "Maasin", "Salogon", "Bayog", "Salcedo", "Mamhut Norte", "Tingui-an", "Pis-anan", "Egaña", "Mahayag", "San Vicente", "Castilla", "Teraza", "San Isidro", "Kabuhi", "Batangan", "Nabag-o", "Katidtuan", "Magatos", "Dolo", "New Clarin"),
		longitude = c(120.6898, 120.6745, 119.8986, 119.9694, 121.7483, 121.7902, 121.1469, 121.1978, 120.7662, 120.773, 120.9191, 121.027, 123.3764, 123.3767, 123.6332, 123.643, 121.2139, 121.2652, 117.9132, 117.703, 122.6648, 122.6575, 123.104, 123.0992, 122.0679, 122.0048, 124.3179, 124.3506, 124.9295, 124.9472, 123.4567, 123.4233, 125.1176, 125.1581, 124.8608, 124.7997, 125.1849, 125.1987),
		latitude = c(17.9881, 17.9921, 15.8174, 15.846, 16.8658, 16.9001, 16.5345, 16.5264, 15.4027, 15.436, 15.056, 15.0659, 13.3829, 13.4193, 13.1811, 13.2128, 13.2874, 13.254, 8.9171, 8.7532, 11.2724, 11.2555, 11.4847, 11.4478, 10.7684, 10.7458, 9.9334, 9.9815, 11.1368, 11.1406, 8.1117, 8.0867, 7.9022, 7.9585, 7.0969, 7.0863, 6.8005, 6.751),
		geo_uncertainty = c(2284, 1498, 1401, 4878, 1375, 2665, 1610, 1761, 1142, 1641, 1365, 1898, 1464, 1562, 1497, 2148, 2869, 2041, 7229, 4055, 867, 2171, 1840, 1558, 1949, 1385, 1963, 1275, 1788, 1415, 2234, 174, 3434, 2846, 2663, 1792, 2247, 2280)
	)
	d <- cbind(d, places[d$vil, ])
	d$country <- "Philippines"
	d$geo_from_source <- FALSE
	d$geo_source <- "https://github.com/faeldon/philippines-json-maps"

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$currency <- "PHP"
	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$record_id <- as.integer(1:nrow(d))
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d[c("vil", "name", "production", "loss", "kg_cavan", "hybrid", "cropland_used")] <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
