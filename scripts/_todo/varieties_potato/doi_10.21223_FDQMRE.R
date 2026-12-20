# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sample_id_: farmer/field seed-lot identifier.
# obs_: plantlet/tuber observation number within seed lot.

carob_script <- function(path) {

"
Dataset for: Presence of seed-borne pest and pathogens on/in the seed produced by farmers in the province of Cotopaxi

Seed degeneration (PSD)  threats potato production in developing countries. PSD is defined as the accumulation of pest and pathogens in/on the seed tuber due to the successive cycles of vegetative propagation leading potentially to a yield and quality reduction (Thomas-Sharma et al., 2016; Pl. Path. [vol 65, issue 1]). However, the understanding of PSD in the Andes is deficient due to the limited comprehension of the spatial distribution of potato seed- and soil- borne pests and pathogens. For this reason, 260 farmers´ seed lots and fields were surveyed in the province of Cotopaxi-Ecuador from September to October 2018.   The survey was implemented using a stratified sampling design (stratum = Cantons of Latacunga, Pujilí, Salcedo and Saquisilí). The sample size was defined based on the seed replacement rate reported by farmers in a pilot study previously implemented. In each place, farmers kindly provided a sample of (1 to 10) potato seed tubers depending on their willingness. In addition to it, a soil sample was collected from the closest field to the house after farmers provided oral consent. Symptoms and damages on the seed tubers caused by insects and fungi were visually inspected following the methodology suggested by James (1971, [Canadian pl. dis. survey {vol. 51}]) and the photography guide of the main pests and pathogens of the potato crop in Ecuador (Montesdeoca et al., 2013)(Reported in sheet coined 'Insects and Fungi').   Virus identification was carried out on plantlets coming from the tubers assessed previously. This was performed by using the kits and the protocol for DAS-ELISA manufactured and suggested by CIP (2007). Six viruses were identified: PVX, PVS, PVY, APLV, PLRV, and APMoV (Reported in sheet coined 'Virus'). Forty three soil samples out of the 260 were selected depending on the farmers' field altitude and landscape location (Reported in sheet coined 'nematodes'). These were sent to the laboratory of Plant Protection of the National Agriculture Research Center (INIAP) for nematodes identification. Nematodes were identified according to the methodologies of Oostenbrink (1960) and Fenwick (1940).   It is expected that this database contributes to a deeper knowledge about the presence of seed-borne pests and pathogens in the tropical highlands of Ecuador and to design better seed system interventions.;The dataset contains data about presence of seed-borne pest and pathogens on/in the seed produced by farmers in the province of Cotopaxi.
"

	issues <- "
	Andean potato latent virus and Andean potato mottle virus are not yet in terminag values_disease; kept in disease.
	156 pilot-study rows (piloto1-16) are absent from ID_Information (canton/altitude NA; Latacunga/Cotopaxi capital centroid used).
	No planting/harvest dates (survey Sep-Oct 2018), yield, fertilizer, or irrigation reported.
	Insects_Fungi.csv (no header; 16 fields vs 15 dictionary scores) and Nematodes.csv (43-sample soil subset) are not processed.
	"

	notes <- "
	Six DAS-ELISA virus presence columns (0/1) are stored in long as disease_incidence (0 or 100 %); sample_id_ is the farmer/field seed-lot ID (not a soil/water sample_id).
	ID_Information lookup matches on ID+Variety and falls back to ID alone for 35 rows where Virus records Variety=\"Otra\" (resolved via Other_Name); canton centroids are from gazetteer (geo_from_source = FALSE).
	Not processed: Insects_Fungi.csv, Nematodes.csv, DataDictionary files, Index.
	"

	uri <- "doi:10.21223/FDQMRE"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=8, minor=1,
		data_organization = "CIP; WUR",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "variety",
		response_vars = "disease_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "ID_Information.csv"]
	r1 <- read.csv(f1, sep=";", na.strings=c("NA", ""))
	f2 <- ff[basename(ff) == "Virus.csv"]
	r2 <- read.csv(f2, sep=";", na.strings=c("NA", ""))
	variety <- trimws(as.character(r2$Variety))
	other <- trimws(as.character(r2$Other_Name))
	use_other <- variety == "Otra" & !is.na(other) & nzchar(other)
	variety[use_other] <- other[use_other]

	d <- data.frame(
		trial_id = "Cotopaxi_seed_2018",
		country = "Ecuador",
		adm1 = "Cotopaxi",
		crop = "potato",
		variety = variety,
		treatment = variety,
		record_id = seq_len(nrow(r2)),
		sample_id_ = trimws(as.character(r2$ID)),
		obs_ = as.integer(r2$Obs),
		vkey_ = paste(trimws(as.character(r2$ID)), trimws(as.character(r2$Variety))),
		stress = "disease",
		on_farm = TRUE,
		is_survey = TRUE
	)
	info_kv <- data.frame(
		vkey_ = paste(trimws(as.character(r1$ID)), trimws(as.character(r1$Variety))),
		loc_kv_ = trimws(as.character(r1$Location)),
		elev_kv_ = as.numeric(r1$Altitude)
	)
	info_kv <- info_kv[!duplicated(info_kv$vkey_), ]
	info_id <- data.frame(
		sample_id_ = trimws(as.character(r1$ID)),
		loc_id_ = trimws(as.character(r1$Location)),
		elev_id_ = as.numeric(r1$Altitude)
	)
	info_id <- info_id[!duplicated(info_id$sample_id_), ]
	d <- merge(d, info_kv, by="vkey_", all.x=TRUE, sort=FALSE)
	d <- merge(d, info_id, by="sample_id_", all.x=TRUE, sort=FALSE)
	loc <- ifelse(!is.na(d$loc_kv_), d$loc_kv_, d$loc_id_)
	loc[loc == "Pujili"] <- "Pujilí"
	loc[loc == "Saquisili"] <- "Saquisilí"
	d$elevation <- ifelse(!is.na(d$elev_kv_), d$elev_kv_, d$elev_id_)
	d$adm2 <- loc
	d$location <- loc
	d$vkey_ <- d$loc_kv_ <- d$elev_kv_ <- d$loc_id_ <- d$elev_id_ <- NULL

	# Canton centroids from gazetteer; pilot rows without canton fall back to Latacunga (Cotopaxi capital)
	geo <- data.frame(
		adm2 = c("Latacunga", "Pujilí", "Salcedo", "Saquisilí"),
		latitude = c(-0.9352, -0.9576, -1.0455, -0.8399),
		longitude = c(-78.6155, -78.6964, -78.5906, -78.6670),
		geo_uncertainty = 15000,
		geo_source = "gazetteer",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE, sort=FALSE)
	miss_geo <- is.na(d$latitude)
	d$latitude[miss_geo] <- -0.9352
	d$longitude[miss_geo] <- -78.6155
	d$geo_uncertainty[miss_geo] <- 25000
	d$geo_source[miss_geo] <- "gazetteer"
	d$geo_from_source[miss_geo] <- FALSE
	d <- d[order(d$record_id), ]
	rownames(d) <- NULL

	vspecs <- list(
		list("Presence_PVX", "potato virus X"),
		list("Presence_PVS", "potato virus S"),
		list("Presence_PVY", "potato virus Y"),
		list("Presence_PLRV", "potato leafroll virus"),
		list("Presence_APLV", "Andean potato latent virus"),
		list("Presence_APMoV", "Andean potato mottle virus")
	)
	dlong <- do.call(rbind, lapply(seq_along(vspecs), function(i) {
		val <- as.integer(r2[[vspecs[[i]][[1]]]])
		keep <- !is.na(val)
		data.frame(
			record_id = d$record_id[keep],
			order = i,
			disease = vspecs[[i]][[2]],
			disease_incidence = as.character(val[keep] * 100)
		)
	}))

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
