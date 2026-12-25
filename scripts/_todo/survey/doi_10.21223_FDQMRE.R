# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sampled: what was examined (seed tubers, plants grown from seed tubers, soil).
# sample_size: number of tubers or plants examined.
# disorder: tuber disorder that is not a pest or disease (cracking, mechanical damage, misshapen, immature).
# disorder_incidence: tubers with the disorder (%).
# nematode_cysts: number of viable cysts in 100 g of soil.
# nematode_eggs: number of eggs in 1 g of soil.

## NEW VALUES
# pest_species: Tylenchus, Aphelenchoides, Criconema, Xiphinema

carob_script <- function(path) {

"Dataset for: Presence of seed-borne pest and pathogens on/in the seed produced by farmers in the province of Cotopaxi

Seed degeneration (PSD)  threats potato production in developing countries. PSD is defined as the accumulation of pest and pathogens in/on the seed tuber due to the successive cycles of vegetative propagation leading potentially to a yield and quality reduction (Thomas-Sharma et al., 2016; Pl. Path. [vol 65, issue 1]). However, the understanding of PSD in the Andes is deficient due to the limited comprehension of the spatial distribution of potato seed- and soil- borne pests and pathogens. For this reason, 260 farmers´ seed lots and fields were surveyed in the province of Cotopaxi-Ecuador from September to October 2018.
The survey was implemented using a stratified sampling design (stratum = Cantons of Latacunga, Pujilí, Salcedo and Saquisilí). The sample size was defined based on the seed replacement rate reported by farmers in a pilot study previously implemented. In each place, farmers kindly provided a sample of (1 to 10) potato seed tubers depending on their willingness. In addition to it, a soil sample was collected from the closest field to the house after farmers provided oral consent. Symptoms and damages on the seed tubers caused by insects and fungi were visually inspected following the methodology suggested by James (1971, [Canadian pl. dis. survey {vol. 51}]) and the photography guide of the main pests and pathogens of the potato crop in Ecuador (Montesdeoca et al., 2013)(Reported in sheet coined \"Insects and Fungi\").
Virus identification was carried out on plantlets coming from the tubers assessed previously. This was performed by using the kits and the protocol for DAS-ELISA manufactured and suggested by CIP (2007). Six viruses were identified: PVX, PVS, PVY, APLV, PLRV, and APMoV (Reported in sheet coined \"Virus\"). Forty three soil samples out of the 260 were selected depending on the farmers’ field altitude and landscape location (Reported in sheet coined \"nematodes\"). These were sent to the laboratory of Plant Protection of the National Agriculture Research Center (INIAP) for nematodes identification. Nematodes were identified according to the methodologies of Oostenbrink (1960) and Fenwick (1940).
It is expected that this database contributes to a deeper knowledge about the presence of seed-borne pests and pathogens in the tropical highlands of Ecuador and to design better seed system interventions.;The dataset contains data about presence of seed-borne pest and pathogens on/in the seed produced by farmers in the province of Cotopaxi."

	issues <- "
	Yield, crop management and planting dates are not reported.
	Insects_Fungi.csv and Nematodes.csv have no column names. The order of the dictionary was used.
	Farmer 264 is listed in two cantons, Saquisili and Latacunga. The first was used.
	The canton of the farmers in the pilot study, and of a few others, is not known. They have the centroid of the province.
	"

	notes <- "
	Each record is one variety of one farmer. Seed lots of the same variety from one field are combined.
	The farmer number is the last part of the ID. An ID such as v2260 is another field of farmer 60.
	Tubers and plants were scored as 0 or 1. They were summarized as the % of tubers or plants per record.
	The number of tubers for each Index in Insects_Fungi.csv is the same as N_Sample in ID_Information.csv for 339 of 355 lots.
	Pest severity is the % of seed tubers with damage.
	For nematodes, pest incidence is the number of larvae in 100 cm3 of soil. The soil was from the field closest to the house.
	These farmers were also interviewed for dataset P3/GONFFA, but the farmer numbers do not match.
	NOT PROCESSED
	The age class of the seed tubers (immature, ok, old).
	The infestation level of Globodera and Meloidogyne (classes of the counts), and saprophytic nematodes.
	"

	uri <- "doi:10.21223/FDQMRE"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=8, minor=1,
		data_organization = "CIP; WUR; INIAP",
		publication = "doi:10.1007/s13593-022-00840-1",
		project = NA,
		related_to = "survey:doi_10.21223_P3_GONFFA",
		design = "Farm survey stratified by canton, with samples of up to 10 seed tubers per seed lot",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "disease_incidence;pest_severity;pest_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,
		carob_effort = 6
	)

	f1 <- ff[basename(ff) == "ID_Information.csv"]
	f2 <- ff[basename(ff) == "Insects_Fungi.csv"]
	f3 <- ff[basename(ff) == "Nematodes.csv"]
	f4 <- ff[basename(ff) == "Virus.csv"]

	r1 <- read.csv(f1, sep=";", na.strings=c("NA", ""), fileEncoding="UTF-8-BOM")
	r4 <- read.csv(f4, sep=";", na.strings=c("NA", ""), fileEncoding="UTF-8-BOM")
	# each line is quoted in these files
	r2 <- read.csv(text=gsub("\"", "", readLines(f2)), sep=";", header=FALSE, na.strings=c("NA", ""))
	r3 <- read.csv(text=gsub("\"", "", readLines(f3)), sep=";", header=FALSE, na.strings=c("NA", ""), strip.white=TRUE)

	names(r2) <- c("Index", "black scurf", "common scab", "cracking", "fusarium", "silver scurf", "powdery scab", "Andean potato weevil", "potato tuber moth", "white grub", "wireworm", "flea beetle", "mechanical damage", "misshapen", "immature", "age")
	names(r3) <- c("ID", "Globodera", "Tylenchus", "Pratylenchus", "Aphelenchoides", "Heterodera", "Meloidogyne", "Paratylenchus", "saprophytes", "Tylenchorhynchus", paste0("other", 1:5), "name1", "name2", "n_Globodera", "cysts", "eggs", "level_Globodera", "n_Meloidogyne", "level_Meloidogyne", "n_Paratylenchus", "n_Pratylenchus", "n_saprophytes", "n_Tylenchorhynchus", "n_Tylenchus", "n_other1", "n_other2")

	r4$Variety <- ifelse(r4$Variety %in% "Otra", r4$Other_Name, r4$Variety)
	r4$Variety[r4$Variety == "Papa peruana"] <- "Peruana"

	r1$ID <- tolower(r1$ID)
	r4$ID <- gsub(" ", "", tolower(r4$ID))
	r1$Variety <- carobiner::fix_name(tolower(r1$Variety), "title")
	r4$Variety <- carobiner::fix_name(tolower(r4$Variety), "title")

	lots <- unique(rbind(r1[!is.na(r1$Index), c("ID", "Variety")], r4[, c("ID", "Variety")]))
	lots$record_id <- 1:nrow(lots)

	farms <- r1[!is.na(r1$Location), c("ID", "Location", "Altitude")]
	farms <- farms[!duplicated(farms$ID), ]
	d <- merge(lots, farms, by="ID", all.x=TRUE)

	d <- data.frame(
		record_id = d$record_id,
		hhid = gsub("^v[0-9][0-9]", "", d$ID),
		field_id = d$ID,
		country = "Ecuador",
		adm1 = "Cotopaxi",
		adm2 = carobiner::replace_values(d$Location, c("Pujili", "Saquisili"), c("Pujilí", "Saquisilí")),
		elevation = d$Altitude,
		date = "2018-09",
		crop = "potato",
		variety = d$Variety,
		on_farm = TRUE,
		is_survey = TRUE
	)
	d$variety[d$variety == "NA"] <- NA

	# centroids of the cantons, and of the province
	geo <- data.frame(
		adm2 = c("Latacunga", "Pujilí", "Salcedo", "Saquisilí", NA),
		longitude = c(-78.5311, -78.8627, -78.5418, -78.7303, -78.8565),
		latitude = c(-0.8051, -1.0073, -1.0507, -0.8267, -0.8580),
		geo_uncertainty = c(35100, 37500, 34000, 10900, 61700),
		geo_from_source = FALSE,
		geo_source = "GADM 4.1"
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$location <- ifelse(is.na(d$adm2), "Cotopaxi", d$adm2)

	# seed tubers
	index <- unique(r1[!is.na(r1$Index), c("Index", "ID", "Variety")])
	index <- merge(index, lots, by=c("ID", "Variety"))
	index <- index[!duplicated(index$Index), c("Index", "record_id")]
	r2 <- merge(index, r2, by="Index")
	percent <- function(x) round(100 * mean(x, na.rm=TRUE), 1)
	tubers <- lapply(names(r2)[3:16], \(v) {
		a <- aggregate(list(value=r2[[v]]), r2["record_id"], percent)
		a$sample_size <- aggregate(r2[[v]], r2["record_id"], length)$x
		a$name <- v
		a
	})
	tubers <- do.call(rbind, tubers)
	tubers$sampled <- "seed tubers"
	i <- tubers$name %in% c("black scurf", "common scab", "fusarium", "silver scurf", "powdery scab")
	j <- tubers$name %in% c("cracking", "mechanical damage", "misshapen", "immature")
	tubers$disease[i] <- tubers$name[i]
	tubers$disease_incidence[i] <- paste0(tubers$value[i], "%")
	tubers$disorder[j] <- tubers$name[j]
	tubers$disorder_incidence[j] <- tubers$value[j]
	tubers$pest_species[!(i | j)] <- tubers$name[!(i | j)]
	tubers$pest_severity[!(i | j)] <- as.character(tubers$value[!(i | j)])
	tubers$severity_scale[!(i | j)] <- "0-100 (% of tubers)"
	tubers$name <- tubers$value <- NULL

	# virus in plants
	r4 <- merge(r4, lots, by=c("ID", "Variety"))
	virus <- c(PVX="potato virus X", PVS="potato virus S", PVY="potato virus Y", PLRV="potato leafroll virus", APLV="Andean potato latent virus", APMoV="Andean potato mottle virus")
	plants <- lapply(names(virus), \(v) {
		x <- r4[[paste0("Presence_", v)]]
		a <- aggregate(list(disease_incidence=x), r4["record_id"], percent)
		a$disease_incidence <- paste0(a$disease_incidence, "%")
		a$sample_size <- aggregate(x, r4["record_id"], length)$x
		a$disease <- virus[[v]]
		a
	})
	plants <- do.call(rbind, plants)
	plants$sampled <- "plants grown from seed tubers"

	# nematodes in soil. The letter is another field of the same farmer.
	r3$sample_id <- paste0(tolower(r3$ID), ifelse(duplicated(r3$ID), "_2", ""))
	r3$ID <- gsub("[ab]$", "", tolower(r3$ID))
	first <- lots[!duplicated(lots$ID), c("ID", "record_id")]
	r3 <- merge(r3, first, by="ID")
	genera <- c("Globodera", "Tylenchus", "Pratylenchus", "Meloidogyne", "Paratylenchus", "Tylenchorhynchus")
	soil <- lapply(genera, \(v) {
		data.frame(
			record_id = r3$record_id,
			sample_id = r3$sample_id,
			pest_species = v,
			pest_incidence = ifelse(r3[[v]] == 0, 0L, as.integer(r3[[paste0("n_", v)]]))
		)
	})
	# not found in any sample
	absent <- data.frame(
		record_id = rep(r3$record_id, 2),
		sample_id = rep(r3$sample_id, 2),
		pest_species = rep(c("Aphelenchoides", "Heterodera"), each=nrow(r3)),
		pest_incidence = 0L
	)
	other <- data.frame(
		record_id = rep(r3$record_id, 2),
		sample_id = rep(r3$sample_id, 2),
		pest_species = gsub(" sp.", "", c(r3$name1, r3$name2), fixed=TRUE),
		pest_incidence = as.integer(c(r3$n_other1, r3$n_other2))
	)
	other <- other[!is.na(other$pest_species), ]
	soil <- rbind(do.call(rbind, soil), absent, other)
	cysts <- data.frame(sample_id = r3$sample_id, pest_species = "Globodera", nematode_cysts = r3$cysts, nematode_eggs = r3$eggs)
	soil <- merge(soil, cysts, by=c("sample_id", "pest_species"), all.x=TRUE)
	soil$sampled <- "soil"

	long <- carobiner::bindr(tubers, plants, soil)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
