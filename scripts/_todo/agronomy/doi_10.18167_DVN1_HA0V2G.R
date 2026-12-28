# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trial_type: "collection" (species compared without weeds) or "weed control"
# fructification_days: days from sowing to the first fruits
# bare_soil_cover: percentage of the soil that is not covered
# leaf_number: number of leaves per plant

## NEW VALUES
# crop: Canavalia gladiata (sword bean, cover crop)
# crop: Lens nigricans (lentil species, cover crop)
# crop: Lotus corniculatus (bird's-foot trefoil, cover crop)
# crop: Macrotyloma axillare (perennial horse gram, cover crop)
# crop: Neonotonia wightii (perennial soybean, cover crop)


carob_script <- function(path) {

"
Cover plant and weed control experimental data from field trials in Reunion (2016-2018)

<p>The dataset included experimental data from 10 trials with cover crops performed in Reunion from 2016 to 2018.</p>
<p>The files in the dataset included:</p>
<ul>
<li>\"Trial and species description\" : description of the trials and cover plant species</li>
<li>\"DATARAW\" files: raw measurements of plant coverage, height, number of leaves, phenology and biomass performed in the different trials.</li>
<li>\"DATA_calculated: provides trait variables calculated from the raw measurements per species and trials.</li>
</ul>
"

issues <- "
	Trial 10: the repetition in the cover data has duplicates (10 records); some are probably mislabeled.
	Trial 2: dates of plant cover are all one day earlier than the days after sowing suggest.
	Trial 7: cover of \"Millet\" in the sorghum-sunn hemp mixture (SorCro) is taken as sorghum.
	The product of the herbicide that was used before sowing is not reported.
"

notes <- "
	Each record is a cover crop species in a plot; the components of a mixture share the plot_id.
	yield is the fresh aboveground biomass of the species; only measured in trials 9 and 10.
	Weeds of a mixture are repeated on the record of each component (weed_biomass, dmy_weeds, weed_cover).
	Unsown control plots have crop \"none\". The controls of a repetition can't be told apart; they share a plot_id.
	Trial 10, repetition 1: biomass of cover crops has type \"Weed\"; the mixture code shows what was sown.
	Fertilizer, plot size and sites come from merged cells; blank cells have the value above.
	The mineral fertilizer (N-P-K 36-82-60, 36-77-48, 30-80-60 kg/ha) is taken to be N-P2O5-K2O.
	Two varieties in trials 1 and 2 have two records of phenology; their means are used.
	All trials were irrigated, except the one at Colimaçons. Trials 1 to 6 were weeded by hand.

	NOT PROCESSED: DATA_calculated files (rates, means and weed control indices computed from the other files).
	NOT PROCESSED: DATARAW_phenology: thermal time.
"

	uri <- "doi:10.18167/DVN1/HA0V2G"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIRAD",
		publication = "doi:10.1016/j.eja.2021.126316",
		project = NA,
		design = "unreplicated plots (trials 1 to 8) or 4 repetitions (trials 9 and 10)",
		data_type = "experiment",
		treatment_vars = "crop;variety;intercrops",
		response_vars = "yield;dmy_total;dmy_weeds;ground_cover;weed_cover;plant_height;emergence_days;flowering_days",
		carob_LLM = "Claude Opus 5.6",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Trial and species description.xlsx"]
	f2 <- ff[basename(ff) == "DATARAW_aboveground_biomass.xlsx"]
	f3 <- ff[basename(ff) == "DATARAW_phenology.xlsx"]
	f4 <- ff[basename(ff) == "DATARAW_plant_cover.xlsx"]
	f5 <- ff[basename(ff) == "DATARAW_height_number_of_leaves.xlsx"]
	f6 <- ff[basename(ff) == "Meteorological_data.xlsx"]

	na <- c("", "NA")
	r1 <- read.delim(f1, skip=1, fileEncoding="latin1", na.strings=na)   # a text file
	r2 <- carobiner::read.excel(f2, sheet="Weed control trial data", na=na, fix_names=TRUE)
	r3 <- carobiner::read.excel(f3, sheet="Collection trial data", na=na, fix_names=TRUE)
	r4c <- carobiner::read.excel(f4, sheet="Collection trial data", na=na, fix_names=TRUE, col_types=c("text", "text", "numeric", "date", "text"))
	r4w <- carobiner::read.excel(f4, sheet="Weed control trial data", na=na, fix_names=TRUE, guess_max=2000)
	r5c <- carobiner::read.excel(f5, sheet="Collection trials data", na=na, fix_names=TRUE, col_types=c("text", "text", "date", "numeric", "numeric"))
	r5w <- carobiner::read.excel(f5, sheet="Weed control trials data", na=na, fix_names=TRUE, guess_max=13000)
	r6 <- carobiner::read.excel(f6, sheet="Meteorological_data", na=na, guess_max=2000)

	## species; the scientific names are in the DATA_calculated files
	species <- read.csv(text="
name,crop,variety
Alpiste des Canaries,canary grass,
Antaque blanc,lablab,Antaque blanc
Antaque brendeis,lablab,Antaque brendeis
Antaque guadeloupe,lablab,Antaque guadeloupe
Antaque huile,lablab,Antaque huile
Antaque maurice,lablab,Antaque maurice
Antaque mauve,lablab,Antaque mauve
Antaque plat,lablab,Antaque plat
Antaque rouge,lablab,Antaque rouge
Arachide pérenne,pinto peanut,
Arachide rouge,groundnut,Arachide rouge
Avoine,oats,
Avoine rude,black oats,
Brachiaria decumbens,brachiaria,Brachiaria decumbens
Cajanus cajan IAPAR 43,pigeon pea,IAPAR 43
Centrosema pascuorum,centrosema,Centrosema pascuorum
Chicorée,endive,
Crotalaria juncea,sunn hemp,
Crotalaria retusa,crotalaria,Crotalaria retusa
Crotalaria spectabilis,crotalaria,Crotalaria spectabilis
Crotalaria zanzibarica,crotalaria,Crotalaria zanzibarica
Desmodium ovalifolium,desmodium,Desmodium ovalifolium
Desmodium uncinatum,desmodium,Desmodium uncinatum
Eleusine,finger millet,
Eleusine coracana,finger millet,
Embrevate CRF 0025,pigeon pea,CRF 0025
Embrevate gris,pigeon pea,Embrevate gris
Embrevate local cajanus,pigeon pea,Embrevate local cajanus
Embrevate mandarin,pigeon pea,Embrevate mandarin
Embrevate panaché,pigeon pea,Embrevate panaché
Embérique gamm vert,mung bean,Embérique gamm vert
Embérique gris,mung bean,Embérique gris
Embérique nain,mung bean,Embérique nain
Embérique rouge,mung bean,Embérique rouge
Embérique tanzanie,mung bean,Embérique tanzanie
Fenugrec,fenugreek,
Gesse,grass pea,
Haricot KM,cowpea,Haricot KM
Lentille,Lens nigricans,Lentille
Lentille fouragère,Lens nigricans,Lentille fouragère
Lotus corniculé,Lotus corniculatus,
Lupin blanc,white lupin,
Luzerne,lucerne,
Luzerne (Magali),lucerne,Magali
Macrotyloma axillare,Macrotyloma axillare,
Maïs,maize,
Mi,pearl millet,
Millet,pearl millet,
Millet perlé,pearl millet,
Millet Perlé,pearl millet,
Moha fourrager,foxtail millet,
Moutarde,carinata,
Moutarde blanche,white mustard,
Niger,niger,
Niébé noir,cowpea,Niébé noir
Pennisetum glaucum/purpureum,pearl millet,Pennisetum glaucum x purpureum
Phacélie,phacelia,
Pois cameroun,lima bean,Pois cameroun
Pois cap blanc,lima bean,Pois cap blanc
Pois cap rouge,lima bean,Pois cap rouge
Pois cendré clair,lima bean,Pois cendré clair
Pois de terre,bambara groundnut,
Pois dragée pourpre,lima bean,Pois dragée pourpre
Pois fourrager,pea,
Pois gris,velvet bean,Pois gris
Pois mascate gris,velvet bean,Pois mascate gris
Pois nacré,lima bean,Pois nacré
Pois noir,lima bean,Pois noir
Pois rosé lebreton,lima bean,Pois rosé lebreton
Pois sabre blanc,jack bean,
Pois sabre rouge,Canavalia gladiata,
Pueraria phaseoloides,neustanthus,
Radis,radish,
Sarrasin,buckwheat,
Soja fourrager,Neonotonia wightii,
Sorgho,sorghum,
Sorgho / Moha,sorghum,Sorgho / Moha
Stylosanthes guyanensis,stylosanthes,
Trefle blanc,white clover,
Trefle hybride,clover,Trifolium hybridum
Trefle incarnat,crimson clover,
Trefle micro nain,white clover,Trefle micro nain
Trefle violet,red clover,
Vesce,hairy vetch,
Vesce du bengale,hairy vetch,
Vesce velue,hairy vetch,Vesce velue
Voème,cowpea,
Voème 40j,cowpea,Voème 40j
Voème blanc,cowpea,Voème blanc
Voème david,cowpea,Voème david
Voème malabar,cowpea,Voème malabar
Voème morondave,cowpea,Voème morondave
Voème noir,cowpea,Voème noir
Voème rouge,cowpea,Voème rouge
Voème zépinard,cowpea,Voème zépinard
Weed,none,
Soil,soil,
", na.strings="")

	## d1: trials
	r1 <- r1[!is.na(r1$Trial.ID), ]
	for (v in c("Trial.type", "Site", "Latitude", "Longitude", "Altitude", "Soil.type", "Plot.area.", "Fertilization", "Manual.weed.control")) {
		for (i in 2:nrow(r1)) {
			if (is.na(r1[[v]][i])) r1[[v]][i] <- r1[[v]][i-1]
		}
	}
	d1 <- data.frame(
		trial_id = trimws(r1$Trial.ID),
		trial_type = tolower(r1$Trial.type),
		location = ifelse(grepl("Colima", r1$Site), "Colimaçons", r1$Site),
		latitude = as.numeric(r1$Latitude),
		longitude = as.numeric(r1$Longitude),
		elevation = as.numeric(gsub(" m", "", r1$Altitude)),
		soil_type = r1$Soil.type,
		plot_area = as.numeric(gsub(" .*", "", r1$Plot.area.)),
		planting_date = as.character(as.Date(as.numeric(r1$Sowing.date..dd.mm.yy.), origin="1899-12-30")),
		weeding_done = r1$Manual.weed.control == "yes",
		fertilizer_used = r1$Fertilization != "no",
		Fertilization = gsub("NPK \\(|\\)", "", r1$Fertilization)
	)
	d1$weeding_method <- ifelse(d1$weeding_done, "manual", "none")
	d1$fertilizer_type <- ifelse(d1$fertilizer_used, "NPK", "none")
	d1 <- merge(d1, data.frame(
		Fertilization = c("no", "36-82-60", "36-77-48", "30-80-60"),
		N_fertilizer = c(0, 36, 36, 30),
		P_fertilizer = c(0, 82, 77, 80) / 2.29,
		K_fertilizer = c(0, 60, 48, 60) / 1.2051), by="Fertilization", all.x=TRUE)
	d1$Fertilization <- NULL

	## collection trials: one plot per variety
	d2 <- data.frame(
		trial_id = as.character(r3$Trial.ID),
		name = gsub(" +", " ", trimws(r3$Common.name)),
		emergence_days = r3$Emergence,
		flowering_days = r3$Flowering,
		fructification_days = r3$Fructification
	)
	d2 <- aggregate(d2[, c("emergence_days", "flowering_days", "fructification_days")], d2[, c("trial_id", "name")], mean, na.rm=TRUE)
	d2[is.na(d2)] <- NA    # NaN

	c1 <- data.frame(
		trial_id = r4c$Trial.ID,
		name = gsub(" +", " ", trimws(r4c$Common.name)),
		date = as.character(as.Date(r4c$Date)),
		ground_cover = as.numeric(gsub(",", ".", r4c$Cov))
	)
	c2 <- data.frame(
		trial_id = r5c$Trial.ID,
		name = gsub(" +", " ", trimws(r5c$Common.name)),
		date = as.character(as.Date(r5c$Date)),
		plant_height = r5c$Height,
		leaf_number = r5c$Number.of.leaves
	)
	long1 <- carobiner::bindr(c1, c2)
	dc <- merge(unique(rbind(d2[, c("trial_id", "name")], long1[, c("trial_id", "name")])), d2, by=c("trial_id", "name"), all.x=TRUE)
	dc <- merge(dc, species, by="name", all.x=TRUE)
	dc$plot_id <- paste(dc$trial_id, dc$name, sep="_")
	dc$treatment <- dc$name
	dc$rep <- 1L
	long1$plot_id <- paste(long1$trial_id, long1$name, sep="_")
	long1$crop <- species$crop[match(long1$name, species$name)]

	## weed control trials; key is the plot and the species
	w1 <- data.frame(
		trial_id = as.character(r2$Trial.ID),
		rep = as.integer(r2$Repetition),
		treatment = r2$Mixture.ID,
		name = trimws(r2$Common.name),
		harvest_date = as.character(as.Date(r2$Date)),
		yield = r2$ABV_FM * 1000,
		dmy_total = r2$ABV_DM * 1000
	)
	w2 <- data.frame(
		trial_id = as.character(r4w$Trial.ID),
		rep = as.integer(r4w$Repetition),
		treatment = r4w$Mixture.ID,
		name = trimws(r4w$Common.name),
		date = as.character(as.Date(r4w$Date)),
		cover = r4w$Cov
	)
	w3 <- data.frame(
		trial_id = as.character(r5w$Trial.ID),
		rep = as.integer(r5w$Repetition),
		treatment = r5w$Mixture.ID,
		name = trimws(r5w$Common.name),
		date = as.character(as.Date(r5w$Date)),
		plant_height = r5w$Height,
		leaf_number = r5w$Number.of.leaves
	)
	w2$name[w2$treatment == "SorCro" & w2$name == "Millet"] <- "Sorgho"
	w3$treatment[w3$treatment == "CroCen"] <- "CenCro"
	w1 <- merge(w1, species[, c("name", "crop")], by="name", all.x=TRUE)
	w2 <- merge(w2, species[, c("name", "crop")], by="name", all.x=TRUE)
	w3 <- merge(w3, species[, c("name", "crop")], by="name", all.x=TRUE)
	w1$name <- w2$name <- w3$name <- NULL

	key <- c("trial_id", "rep", "treatment")
	plots <- unique(rbind(w1[, c(key, "crop")], w2[, c(key, "crop")], w3[, c(key, "crop")]))
	plots <- plots[plots$crop != "soil" & !(plots$crop == "none" & plots$treatment != "Weed"), ]
	weeds <- w1[w1$crop == "none", ]
	names(weeds)[names(weeds) == "yield"] <- "weed_biomass"
	names(weeds)[names(weeds) == "dmy_total"] <- "dmy_weeds"
	weeds$crop <- NULL
	dw <- merge(plots, w1[w1$crop != "none", ], by=c(key, "crop"), all.x=TRUE)
	dw$harvest_date <- NULL
	dw <- merge(dw, weeds, by=key, all.x=TRUE)
	dw$yield_moisture <- 100 * (1 - dw$dmy_total / dw$yield)
	dw$plot_id <- paste(dw$trial_id, dw$rep, dw$treatment, sep="_")

	partner <- merge(dw[, c("plot_id", "crop")], unique(dw[, c("plot_id", "crop")]), by="plot_id")
	partner <- unique(partner[partner$crop.x != partner$crop.y, ])
	names(partner) <- c("plot_id", "crop", "intercrops")
	dw <- merge(dw, partner, by=c("plot_id", "crop"), all.x=TRUE)

	d <- carobiner::bindr(dc, dw)
	d$name <- NULL
	d$intercropped <- !is.na(d$intercrops)
	d$intercrops[!d$intercropped] <- "none"
	d$intercrop_type <- ifelse(d$intercropped, "mixed", "none")
	d <- merge(d, d1, by="trial_id", all.x=TRUE)
	d$yield_part <- ifelse(is.na(d$yield), "none", "aboveground biomass")
	d$herbicide_used <- TRUE
	d$irrigated <- d$location != "Colimaçons"
	d$country <- "Réunion"
	d$geo_from_source <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)

	## long table for the weed control trials. Weeds and bare soil go with each component of a mixture
	sown <- w2$treatment != "Weed"
	cover <- w2[sown & !(w2$crop %in% c("none", "soil")), ]
	cover <- cover[order(cover$trial_id, cover$rep, cover$treatment, cover$crop, cover$date), ]
	names(cover)[names(cover) == "cover"] <- "ground_cover"
	wc <- w2[w2$crop == "none", ]
	names(wc)[names(wc) == "cover"] <- "weed_cover"
	bc <- w2[w2$crop == "soil", ]
	names(bc)[names(bc) == "cover"] <- "bare_soil_cover"
	wc$crop <- bc$crop <- NULL
	long2 <- carobiner::bindr(cover, w3)
	long2$plot_id <- paste(long2$trial_id, long2$rep, long2$treatment, sep="_")
	wc$plot_id <- paste(wc$trial_id, wc$rep, wc$treatment, sep="_")
	bc$plot_id <- paste(bc$trial_id, bc$rep, bc$treatment, sep="_")

	v <- c("record_id", "trial_id", "plot_id")
	id <- d[!duplicated(d[, c("plot_id", "crop")]), c(v, "crop")]
	long <- carobiner::bindr(
		merge(id, long1[, c("plot_id", "crop", "date", "ground_cover", "plant_height", "leaf_number")], by=c("plot_id", "crop")),
		merge(id, long2[, c("plot_id", "crop", "date", "ground_cover", "plant_height", "leaf_number")], by=c("plot_id", "crop")),
		merge(id, wc[, c("plot_id", "date", "weed_cover")], by="plot_id"),
		merge(id, bc[, c("plot_id", "date", "bare_soil_cover")], by="plot_id")
	)
	long$crop <- NULL
	long <- long[rowSums(!is.na(long[, c("ground_cover", "plant_height", "leaf_number", "weed_cover", "bare_soil_cover")])) > 0, ]

	## weather
	wth <- data.frame(
		location = ifelse(grepl("Colima", r6$Station), "Colimaçons", r6$Station),
		date = as.character(as.Date(r6$Date)),
		prec = r6$PPT,
		srad = r6$Rg * 1000,     # MJ to kJ
		tmin = r6$Tmin,
		temp = r6$Tmean,
		tmax = r6$Tmax,
		ETP = r6$ETP
	)
	wth <- merge(wth, unique(d1[, c("location", "latitude", "longitude", "elevation")]), by="location", all.x=TRUE)
	wth$station_name <- wth$location
	wth$country <- "Réunion"
	wth$geo_from_source <- TRUE

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
