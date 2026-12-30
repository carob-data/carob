
# Additional traits from RawData / EnvData not yet extracted:
#   RawData: AGRONOMIC_SCORE, SELECTED_CHECK_MARK, TEST_WEIGHT, YRWarriorRace, SPIKE_LENGTH,
#            SPIKELETS/SPIKE, GRAIN APPEARANCE SCORE, PHENOL REACTION SCORE, TILLERS BY METER,
#            TILLERS BY M2, GLUTEN_CONTENT, SEDIMENTATION_INDEX, WINTER_KILL,
#            stage-specific NDVI (NDVI vegetative/booting/heading/grain filling/maturity)
#   EnvData: EMERGENCE_DELAY_BY_DRY_SEED_BED, FOLIAR_DISEASE_DEVELOPMENT, ROOT_DISEASE_DEVELOPMENT,
#            SPIKE_DISEASE_DEVELOPMENT, FROST_DAMAGE_SPIKE, LODGING (categorical), OTHER_CHEMICAL(S),
#            OTHER_MICRONUTRIENT_TOXICITY/DEFICIENCY_Y/N, OTHER_COMMENTS_AND_OBSERVATIONS,
#            WEATHER_COMMENTS, YIELD_FACTOR


proc_wheat <- function(ff) {

	# Redundant summary/template files not read: GrnYld.xls, MeanVal.xls, empty field books, and summary .xlsx workbooks.

	fenv <- ff[grep("EnvData.xls", basename(ff))]
	floc <- ff[grep("Loc_data.xls", basename(ff))]
	fraw <- ff[grep("RawData.xls", basename(ff))]

	norm_key <- function(x) {
		b <- sub("_(RawData|Genotypes_Data|Germplasm_DOIs)\\..*$", "", basename(x), ignore.case=TRUE)
		toupper(gsub("(?<=\\d)(ST|ND|RD|TH)|\\s+", "", b, perl=TRUE))
	}
	find_companion <- function(pat) {
		f <- ff[grep(pat, basename(ff), ignore.case=TRUE)]
		if (length(f) == 0 && length(fraw) == 1) {
			cands <- list.files(dirname(fraw), pattern=pat, ignore.case=TRUE, full.names=TRUE)
			if (length(cands) > 0) {
				f <- cands[norm_key(cands) == norm_key(fraw)]
			}
		}
		if (length(f) > 0) f[1] else NULL
	}
	fdoi <- find_companion("Germplasm_DOIs\\.csv$")
	fgen <- find_companion("Genotypes_Data\\.xls")

	if (carobiner::is_excel(floc)) {
		loc <- carobiner::read.excel(floc)
		if (basename(fraw) %in% c("30TH IBWSN_RawData.xlsx", "31ST IBWSN_RawData.xlsx", "7HRWSN_RawData.xlsx", "4HRWYT_RawData.xlsx", "5HRWYT_RawData.xlsx", "4TH HTWYT_RawData.xlsx", "5TH HTWYT_RawData.xlsx")) {
			suppressWarnings(raw <- carobiner::read.excel(fraw, na=c("", "-")))
		} else {
			raw <- carobiner::read.excel(fraw, na=c("", "-", "."))
		}
		env <- carobiner::read.excel(fenv)
		colnames(raw) <- gsub(" ", ".", colnames(raw))
		colnames(env) <- gsub(" ", ".", colnames(env))
	} else {
		loc <- read.csv(floc, sep = "\t", fileEncoding = "latin1")
		raw <- read.csv(fraw, sep = "\t", fileEncoding = "latin1")	
		env <- read.csv(fenv, sep = "\t", fileEncoding = "latin1")
	}

	read_geno_tbl <- function(f) {
		if (is.null(f)) return(NULL)
		g <- if (carobiner::is_excel(f)) {
			carobiner::read.excel(f)
		} else {
			ln <- readLines(f, n=1, warn=FALSE)
			sep <- if (length(ln) && grepl("\t", ln)) "\t" else ","
			read.csv(f, sep=sep, fileEncoding="latin1", stringsAsFactors=FALSE)
		}
		colnames(g) <- tolower(gsub("[ .]+", "_", trimws(colnames(g))))
		g
	}

	geno <- NULL
	if (!is.null(fdoi)) {
		g <- read_geno_tbl(fdoi)
		if (!is.null(g) && all(c("cid", "sid") %in% colnames(g))) {
			doi_val <- if ("doi" %in% colnames(g)) trimws(as.character(g$doi)) else rep(NA_character_, nrow(g))
			ok_doi <- !is.na(doi_val) & grepl("^10\\.", doi_val)
			doi_clean <- ifelse(ok_doi, paste0("doi:", doi_val), NA_character_)
			sel_val <- if ("selection_history" %in% colnames(g)) trimws(as.character(g$selection_history)) else rep(NA_character_, nrow(g))
			sel_val[sel_val %in% c("", "-") | grepl("doesn't exist", sel_val, ignore.case=TRUE)] <- NA_character_
			geno <- data.frame(
				Cid = as.character(g$cid),
				Sid = as.character(g$sid),
				selection_history = sel_val,
				variety_doi = doi_clean,
				stringsAsFactors = FALSE
			)
		}
	}
	if (!is.null(fgen)) {
		g <- read_geno_tbl(fgen)
		if (!is.null(g) && all(c("cid", "sid") %in% colnames(g))) {
			sel_val <- if ("selection_history" %in% colnames(g)) trimws(as.character(g$selection_history)) else rep(NA_character_, nrow(g))
			sel_val[sel_val %in% c("", "-") | grepl("doesn't exist", sel_val, ignore.case=TRUE)] <- NA_character_
			g2 <- data.frame(
				Cid = as.character(g$cid),
				Sid = as.character(g$sid),
				selection_history = sel_val,
				variety_doi = NA_character_,
				stringsAsFactors = FALSE
			)
			if (is.null(geno)) {
				geno <- g2
			} else {
				m_g <- merge(geno, g2[, c("Cid", "Sid", "selection_history")], by=c("Cid", "Sid"), all=TRUE, suffixes=c("", ".g2"))
				m_g$selection_history <- ifelse(!is.na(m_g$selection_history), m_g$selection_history, m_g$selection_history.g2)
				geno <- m_g[, c("Cid", "Sid", "selection_history", "variety_doi")]
			}
		}
	}
	if (!is.null(geno)) {
		geno <- geno[!duplicated(geno[, c("Cid", "Sid")]), , drop=FALSE]
	}

	standardize_wheat(raw, loc, env, geno)
}


# names in major_weed_species to scientific names (or groups of weeds)
# There can be several names in one value, with or without a separator, and with other text.
# All known names are searched for, the longest first. Text without any known name becomes NA (see weed_remarks).
wheat_weeds <- function(x) {

	m <- matrix(ncol=2, byrow=TRUE, c(
		"agropyrum repens", "Agropyron repens",
		"agropyran repens", "Agropyron repens",
		"agropyron sp", "Agropyron sp.",
		"ageratum conyzoides", "Ageratum conyzoides",
		"ageratum conyziodes", "Ageratum conyzoides",
		"adhaji marrorum", "Alhagi maurorum",
		"alhajimararan", "Alhagi maurorum",
		"alhagi snodo alhagi", "Alhagi pseudalhagi",
		"alhaji suodo alhaji", "Alhagi pseudalhagi",
		"alhaji snodo alhaji", "Alhagi pseudalhagi",
		"alhagi snodoalhagi", "Alhagi pseudalhagi",
		"algahi snodoalhagi", "Alhagi pseudalhagi",
		"alhaji suodoalhaji", "Alhagi pseudalhagi",
		"alhaji souds alhaji", "Alhagi pseudalhagi",
		"afhagi snodo alhagi", "Alhagi pseudalhagi",
		"alhaje soundo al haji", "Alhagi pseudalhagi",
		"alhasi snodo alhagi", "Alhagi pseudalhagi",
		"alhagi snode alhaji", "Alhagi pseudalhagi",
		"alhaji snidolhaji", "Alhagi pseudalhagi",
		"melekotus alhgi snodo alhagi", "Alhagi pseudalhagi",
		"alopecurus mysurides blackgrass", "Alopecurus myosuroides",
		"blackgrass alopecurus myosuroides huds", "Alopecurus myosuroides",
		"alopecurus myosuroides", "Alopecurus myosuroides",
		"amaranthus albus", "Amaranthus albus",
		"amaranthus blitoides", "Amaranthus blitoides",
		"amaranthus bletoidis", "Amaranthus blitoides",
		"amaranthus blitoidis", "Amaranthus blitoides",
		"amaranthus hibridus", "Amaranthus hybridus",
		"a hybridus", "Amaranthus hybridus",
		"amaranthus retroflexus", "Amaranthus retroflexus",
		"am retroplexus", "Amaranthus retroflexus",
		"am vetroflexus", "Amaranthus retroflexus",
		"amaranthus restroflexus", "Amaranthus retroflexus",
		"amaranthus setroflexus", "Amaranthus retroflexus",
		"amaranthus petroflexus", "Amaranthus retroflexus",
		"amarantus retroflexus", "Amaranthus retroflexus",
		"amarantus retraflexus", "Amaranthus retroflexus",
		"amarantus retroflekus", "Amaranthus retroflexus",
		"amarnthus retroflexus", "Amaranthus retroflexus",
		"armaranthus retroflexus", "Amaranthus retroflexus",
		"omaranthus retroflexus", "Amaranthus retroflexus",
		"aramanthus retroflexus", "Amaranthus retroflexus",
		"red root pigweed", "Amaranthus retroflexus",
		"red root pigmeed", "Amaranthus retroflexus",
		"red root pigweed amaranthus retroflexus", "Amaranthus retroflexus",
		"red root prg weed amaranthus retroflexus", "Amaranthus retroflexus",
		"amaranthus spinosus", "Amaranthus spinosus",
		"amaranthus", "Amaranthus sp.",
		"amaranthes", "Amaranthus sp.",
		"amarantus", "Amaranthus sp.",
		"amarathus", "Amaranthus sp.",
		"amanantus", "Amaranthus sp.",
		"amantus", "Amaranthus sp.",
		"wild amaranthus", "Amaranthus sp.",
		"pig weed", "Amaranthus sp.",
		"pigweed", "Amaranthus sp.",
		"anagallis arvensis", "Anagallis arvensis",
		"anagalis arvensis", "Anagallis arvensis",
		"anagalis arbensis", "Anagallis arvensis",
		"anagallis arvensis krishna neel", "Anagallis arvensis",
		"anagallis krishna neel", "Anagallis arvensis",
		"anoda triangularis", "Anoda triangularis",
		"argemone mexicana", "Argemone mexicana",
		"argemene mexicana", "Argemone mexicana",
		"argemona mexicana", "Argemone mexicana",
		"argomona mexicana", "Argemone mexicana",
		"argemons maxicana", "Argemone mexicana",
		"argemon maxicana", "Argemone mexicana",
		"argemon mexican", "Argemone mexicana",
		"argemon mascican", "Argemone mexicana",
		"argemon maxican", "Argemone mexicana",
		"argemn maxiluna", "Argemone mexicana",
		"argeman maxicana", "Argemone mexicana",
		"argermone mexicana", "Argemone mexicana",
		"argemonon mexicana", "Argemone mexicana",
		"argemoni mexicanis", "Argemone mexicana",
		"argenom maxicana", "Argemone mexicana",
		"argenon maxicana", "Argemone mexicana",
		"argenon mexicana", "Argemone mexicana",
		"argenon mexican", "Argemone mexicana",
		"agremon mexican", "Argemone mexicana",
		"aggemon maxicana", "Argemone mexicana",
		"anglimane mexicana", "Argemone mexicana",
		"archimone mexicana", "Argemone mexicana",
		"armigera mexicam", "Argemone mexicana",
		"agrimona mexicana", "Argemone mexicana",
		"agrimona maxicana", "Argemone mexicana",
		"agrimona mexicane", "Argemone mexicana",
		"agrimora mexicana", "Argemone mexicana",
		"agrirrora mexicana", "Argemone mexicana",
		"agrinone mexicana", "Argemone mexicana",
		"argemone", "Argemone sp.",
		"argemene", "Argemone sp.",
		"argimon", "Argemone sp.",
		"argenome", "Argemone sp.",
		"angenone", "Argemone sp.",
		"artemisia vulgaris", "Artemisia vulgaris",
		"artemisa vulgaris", "Artemisia vulgaris",
		"artemisia", "Artemisia sp.",
		"artemisa", "Artemisia sp.",
		"artemisie", "Artemisia sp.",
		"artemesis", "Artemisia sp.",
		# "wild onion" is Asphodelus tenuifolius in wheat in India
		"wild onion", "Asphodelus tenuifolius",
		"wildonion", "Asphodelus tenuifolius",
		"wild inion", "Asphodelus tenuifolius",
		"wid inion", "Asphodelus tenuifolius",
		"wild arion", "Asphodelus tenuifolius",
		"wild onim", "Asphodelus tenuifolius",
		"wiluminon", "Asphodelus tenuifolius",
		"aspodelus", "Asphodelus sp.",
		"common orache atriplex patula", "Atriplex patula",
		"commom orache atriplex patula", "Atriplex patula",
		"atriplex", "Atriplex sp.",
		"avena fatua", "Avena fatua",
		"a fatua", "Avena fatua",
		"avena fatra", "Avena fatua",
		"avena fatva", "Avena fatua",
		"avena fotua", "Avena fatua",
		"avena falua", "Avena fatua",
		"avena faltra", "Avena fatua",
		"avena latya", "Avena fatua",
		"avena fitaas", "Avena fatua",
		"avina fatua", "Avena fatua",
		"avina futua", "Avena fatua",
		"avinafatua", "Avena fatua",
		"evana fotua", "Avena fatua",
		"evanafotua", "Avena fatua",
		"evena fatua", "Avena fatua",
		"evena fatum", "Avena fatua",
		"evena fotua", "Avena fatua",
		"evena futua", "Avena fatua",
		"evenafotua", "Avena fatua",
		"arena fatua", "Avena fatua",
		"arena falero", "Avena fatua",
		"arena faliño", "Avena fatua",
		"arena folevea", "Avena fatua",
		"wild oat avena fatua", "Avena fatua",
		"wild oats avena fatua", "Avena fatua",
		"avena silvestre avena fatua", "Avena fatua",
		"avena silvestre avena tatua", "Avena fatua",
		"avena silvestre avena totua", "Avena fatua",
		"avena silvestre avena fotua", "Avena fatua",
		"arena silvestre avena fatua", "Avena fatua",
		"avena ludoviciana", "Avena ludoviciana",
		"avena sativa", "Avena sativa",
		"avena stiva", "Avena sativa",
		"arenasoliceo", "Avena sativa",
		"volunteer oats", "Avena sativa",
		"avena sterilis", "Avena sterilis",
		"avena sterelis", "Avena sterilis",
		"avena strilis", "Avena sterilis",
		"aena sterilis", "Avena sterilis",
		# "wild oat" can be A. fatua, A. sterilis or A. ludoviciana
		"avena", "Avena sp.",
		"avenna", "Avena sp.",
		"avenua", "Avena sp.",
		"arena", "Avena sp.",
		"avbha oat", "Avena sp.",
		"avena aat", "Avena sp.",
		"avena l", "Avena sp.",
		"avena spp wild oat", "Avena sp.",
		"avena silvestre", "Avena sp.",
		"oat", "Avena sp.",
		"oats", "Avena sp.",
		"wild oat", "Avena sp.",
		"wild oats", "Avena sp.",
		"wilds oats", "Avena sp.",
		"wildoat", "Avena sp.",
		"wild oatas", "Avena sp.",
		"wild aot", "Avena sp.",
		"wild otas", "Avena sp.",
		"wild out", "Avena sp.",
		"wild outs", "Avena sp.",
		"wild art", "Avena sp.",
		"wild bat", "Avena sp.",
		"wila oat", "Avena sp.",
		"wilel oats", "Avena sp.",
		"wilol oats", "Avena sp.",
		"wied oats", "Avena sp.",
		"wield oats", "Avena sp.",
		"mild oat", "Avena sp.",
		"invalid aot", "Avena sp.",
		"wild aots grass", "Avena sp.",
		"barbarea vulgaris", "Barbarea vulgaris",
		"barbarea vularis", "Barbarea vulgaris",
		"yellow rocket barbarea vulgaris", "Barbarea vulgaris",
		"beckmannia syzigachne", "Beckmannia syzigachne",
		"beta vulgaris", "Beta vulgaris",
		"beta bulgaris", "Beta vulgaris",
		"beta valgaris", "Beta vulgaris",
		"beta vulgaries", "Beta vulgaris",
		"wild beets beta vulgaris", "Beta vulgaris",
		"bidens farulaefolia", "Bidens ferulifolia",
		"bidens farulaefoliu", "Bidens ferulifolia",
		# "black jack" is Bidens pilosa
		"bidens pilosa", "Bidens pilosa",
		"bidenspilosa", "Bidens pilosa",
		"bidenspolosa", "Bidens pilosa",
		"bideus pilosa", "Bidens pilosa",
		"videns pilosa", "Bidens pilosa",
		"bidens pilosa grass", "Bidens pilosa",
		"bidends pilosa grass", "Bidens pilosa",
		"black jack", "Bidens pilosa",
		"balck jack", "Bidens pilosa",
		"blacksack", "Bidens pilosa",
		"bidens", "Bidens sp.",
		"brassica campestris", "Brassica campestris",
		"brasica campestris", "Brassica campestris",
		"brassica campestry", "Brassica campestris",
		"brassca campestris", "Brassica campestris",
		"brasica campestris nab0", "Brassica campestris",
		"nabo brommica competriz", "Brassica campestris",
		"nabo", "Brassica campestris",
		"nobo", "Brassica campestris",
		"brassica nigra", "Brassica nigra",
		"yuyo o mostaza brassica nigra", "Brassica nigra",
		"yuyo o mostaza brasica nigra", "Brassica nigra",
		"yuyo o mostaza bassica nigra", "Brassica nigra",
		"yuyo o mastaza brassica nigre", "Brassica nigra",
		"yuyoo mostaza brossica nigra", "Brassica nigra",
		"yuyoo mostaza brosica nigra", "Brassica nigra",
		"brassica rapa", "Brassica rapa",
		"brassica ropa", "Brassica rapa",
		"brassica", "Brassica sp.",
		"brasica", "Brassica sp.",
		"brasicco", "Brassica sp.",
		"brassico", "Brassica sp.",
		"brosica", "Brassica sp.",
		"brosicco", "Brassica sp.",
		"brossico", "Brassica sp.",
		"brasiea", "Brassica sp.",
		"bramopsis inermis", "Bromopsis inermis",
		"bromus catharticus", "Bromus catharticus",
		"bromus inermis", "Bromus inermis",
		"bromas inermis", "Bromus inermis",
		"bromus lanatus", "Bromus lanatus",
		"bronus lanatus", "Bromus lanatus",
		"bromus tacturum", "Bromus tectorum",
		"bromus uniloides", "Bromus unioloides",
		"cebadilla criolla bromus unilioides", "Bromus unioloides",
		"bromus", "Bromus sp.",
		"bronus", "Bromus sp.",
		"brome", "Bromus sp.",
		"calystegiahederace", "Calystegia hederacea",
		"cannibis ruderalis", "Cannabis ruderalis",
		"cannabis sativa", "Cannabis sativa",
		"cannabis nativa", "Cannabis sativa",
		"cannabis sateva", "Cannabis sativa",
		"cannabis satira", "Cannabis sativa",
		"canabis sativa", "Cannabis sativa",
		"cannatrin sative", "Cannabis sativa",
		"cannavis sativa", "Cannabis sativa",
		"cannevis sativa", "Cannabis sativa",
		"canneris satevar", "Cannabis sativa",
		"cannene sitiva", "Cannabis sativa",
		"carmabis sativa", "Cannabis sativa",
		"lahnalns sativa", "Cannabis sativa",
		"cannabis", "Cannabis sp.",
		"canabus", "Cannabis sp.",
		"capsella bursa pastoris", "Capsella bursa-pastoris",
		"carthamus oxyacantha", "Carthamus oxyacanthus",
		"carthamous oxyacantha", "Carthamus oxyacanthus",
		"carthimus oxycantha", "Carthamus oxyacanthus",
		"carthinus oxicantha", "Carthamus oxyacanthus",
		"wild sufflower carthamus oxicanthus", "Carthamus oxyacanthus",
		"oxycanthus", "Carthamus oxyacanthus",
		"carthamus tinctorius", "Carthamus tinctorius",
		"cartamus", "Carthamus sp.",
		"cenchrus", "Cenchrus sp.",
		"cenenrus", "Cenchrus sp.",
		"centaurea depressa", "Centaurea depressa",
		"centarea depressa", "Centaurea depressa",
		"centanrea depresso", "Centaurea depressa",
		"centaurea depreso", "Centaurea depressa",
		"centaurea depresia", "Centaurea depressa",
		"iberian star chistle centauria iberica", "Centaurea iberica",
		"cepha lanaplos segetum", "Cephalonoplos segetum",
		"cepha lanoplos segetum", "Cephalonoplos segetum",
		"chenopodium album", "Chenopodium album",
		"chenopodium alba", "Chenopodium album",
		"chenopodium albua", "Chenopodium album",
		"chenopodium albun", "Chenopodium album",
		"chenopodium algum", "Chenopodium album",
		"chenopodium abloa", "Chenopodium album",
		"chenopodium albium", "Chenopodium album",
		"chenopodium alboum", "Chenopodium album",
		"chenopodium lbum", "Chenopodium album",
		"chenopodiun album", "Chenopodium album",
		"chenopodioum album", "Chenopodium album",
		"chenopodum album", "Chenopodium album",
		"chenopodum albm", "Chenopodium album",
		"chenopidium album", "Chenopodium album",
		"chenopidum album", "Chenopodium album",
		"chenopofium album", "Chenopodium album",
		"chenoppdium album", "Chenopodium album",
		"chenododim album", "Chenopodium album",
		"chebipodium album", "Chenopodium album",
		"chebopodium album", "Chenopodium album",
		"cehopodium album", "Chenopodium album",
		"cenopodium album", "Chenopodium album",
		"chinopodium album", "Chenopodium album",
		"chinopodium albun", "Chenopodium album",
		"chinopudium album", "Chenopodium album",
		"chinopium album", "Chenopodium album",
		"chiropodium album", "Chenopodium album",
		"henopodium album", "Chenopodium album",
		"shenopodym albym", "Chenopodium album",
		"c album", "Chenopodium album",
		"c albam", "Chenopodium album",
		"g album", "Chenopodium album",
		"bathua chenopodium album", "Chenopodium album",
		"bathu chenopodium album", "Chenopodium album",
		"thil chenopodium album", "Chenopodium album",
		"bathua", "Chenopodium album",
		"bathu", "Chenopodium album",
		"batho", "Chenopodium album",
		"bathre", "Chenopodium album",
		"bathan", "Chenopodium album",
		"lambs quarter", "Chenopodium album",
		"lambs quarters", "Chenopodium album",
		"lambsquarter", "Chenopodium album",
		"lambsquater", "Chenopodium album",
		"chenopodium murale", "Chenopodium murale",
		"chenopodium", "Chenopodium sp.",
		"chenopadium", "Chenopodium sp.",
		"chenopidium", "Chenopodium sp.",
		"chenopodioum", "Chenopodium sp.",
		"chenopodeum", "Chenopodium sp.",
		"chenopodia", "Chenopodium sp.",
		"chenopium", "Chenopodium sp.",
		"chenoplodium", "Chenopodium sp.",
		"chenpodium", "Chenopodium sp.",
		"cheno podivum", "Chenopodium sp.",
		"chebioiduynm", "Chenopodium sp.",
		"chemopodium", "Chenopodium sp.",
		"chernopodium", "Chenopodium sp.",
		"cehonopodium", "Chenopodium sp.",
		"chinopodium", "Chenopodium sp.",
		"chinopidium", "Chenopodium sp.",
		"chinopium", "Chenopodium sp.",
		"chinepodium", "Chenopodium sp.",
		"chinopordium", "Chenopodium sp.",
		"chincodium", "Chenopodium sp.",
		"duamopoelium", "Chenopodium sp.",
		"chual", "Chenopodium sp.",
		"quelite chenopodium sp", "Chenopodium sp.",
		"chicorium intibus", "Cichorium intybus",
		"chicorium", "Cichorium sp.",
		"chicorieum", "Cichorium sp.",
		"chicoricum", "Cichorium sp.",
		"chichorium", "Cichorium sp.",
		"chicarium", "Cichorium sp.",
		"chicerium", "Cichorium sp.",
		"chiconium", "Cichorium sp.",
		"chiconum", "Cichorium sp.",
		"chicosium", "Cichorium sp.",
		"chivorium", "Cichorium sp.",
		"checorium", "Cichorium sp.",
		"cincoriam", "Cichorium sp.",
		"cgucirum", "Cichorium sp.",
		"cirsium arvense", "Cirsium arvense",
		"cirsium ervense", "Cirsium arvense",
		"cirslum arvense", "Cirsium arvense",
		"cirsum arvense", "Cirsium arvense",
		"circium arvense", "Cirsium arvense",
		"cercium avensis", "Cirsium arvense",
		"cersium arvensis", "Cirsium arvense",
		"canada thistle", "Cirsium arvense",
		"canada thistl", "Cirsium arvense",
		"canada thistlg", "Cirsium arvense",
		"leh cirsium arbense", "Cirsium arvense",
		"leh", "Cirsium arvense",
		# "wandering jew" is Commelina benghalensis in East Africa
		"commelina benghalensis", "Commelina benghalensis",
		"wandering jew", "Commelina benghalensis",
		"bengalensis", "Commelina benghalensis",
		"commelina", "Commelina sp.",
		# "correhuela" is Convolvulus arvensis in Mexico
		"convolvulus arvensis", "Convolvulus arvensis",
		"conv arvensis", "Convolvulus arvensis",
		"concolvulus arvensis", "Convolvulus arvensis",
		"convalvulous arvensis", "Convolvulus arvensis",
		"convaluvas arens", "Convolvulus arvensis",
		"convalvulus arronas", "Convolvulus arvensis",
		"convalvulus arvenus", "Convolvulus arvensis",
		"convalvulus avuenas", "Convolvulus arvensis",
		"convelvula arvensis", "Convolvulus arvensis",
		"convolerilus arvensis", "Convolvulus arvensis",
		"convolulus arvensis", "Convolvulus arvensis",
		"convolverlus arvenesis", "Convolvulus arvensis",
		"convolviolus arvensis", "Convolvulus arvensis",
		"convolvolus arvensis", "Convolvulus arvensis",
		"convolvolus arvinsis", "Convolvulus arvensis",
		"convolvulos arvensis", "Convolvulus arvensis",
		"convolvuls arvensis", "Convolvulus arvensis",
		"convolvulis arvensis", "Convolvulus arvensis",
		"convolvulus arv", "Convolvulus arvensis",
		"convolvulus arvensi", "Convolvulus arvensis",
		"convolvulus arvensisi", "Convolvulus arvensis",
		"convolvulus arvesis", "Convolvulus arvensis",
		"convolvulus ravensis", "Convolvulus arvensis",
		"convolvus arvensis", "Convolvulus arvensis",
		"convoluulus arvensis", "Convolvulus arvensis",
		"convonvolus arvensis", "Convolvulus arvensis",
		"convopvulus arvengis", "Convolvulus arvensis",
		"convovulus arvensis", "Convolvulus arvensis",
		"convuluulus arvensis", "Convolvulus arvensis",
		"convulvolus arvensis", "Convolvulus arvensis",
		"convulvulus arvensis", "Convolvulus arvensis",
		"convulvulus arvinsis", "Convolvulus arvensis",
		"convulvolus arvensisil", "Convolvulus arvensis",
		"convuvolus arvensis", "Convolvulus arvensis",
		"naro convolvulus arvense", "Convolvulus arvensis",
		"covolvulus arvensis", "Convolvulus arvensis",
		"cnvolvulus arvensis", "Convolvulus arvensis",
		"con valvulus arvensis", "Convolvulus arvensis",
		"vonvolvulus arvensis", "Convolvulus arvensis",
		"onbulvolus arvinsis", "Convolvulus arvensis",
		"field bindweed", "Convolvulus arvensis",
		"field bind weed", "Convolvulus arvensis",
		"field hindovces", "Convolvulus arvensis",
		"field hind weed convolvulus arvensis", "Convolvulus arvensis",
		"field hind weed convolvolus arvensis", "Convolvulus arvensis",
		"bindwees convolvulus arvensis", "Convolvulus arvensis",
		"correhuela", "Convolvulus arvensis",
		"correo buela", "Convolvulus arvensis",
		"convolvulus", "Convolvulus sp.",
		"convolvulus album", "Convolvulus sp.",
		"convalulos", "Convolvulus sp.",
		"convalulus", "Convolvulus sp.",
		"convalures", "Convolvulus sp.",
		"convalvulos", "Convolvulus sp.",
		"convalvulus", "Convolvulus sp.",
		"convelvolus", "Convolvulus sp.",
		"convolnelus", "Convolvulus sp.",
		"convolnulis", "Convolvulus sp.",
		"convoluvlus", "Convolvulus sp.",
		"convolovalus arvensis", "Convolvulus sp.",
		"convolulus", "Convolvulus sp.",
		"convolvalus", "Convolvulus sp.",
		"convolvolence", "Convolvulus sp.",
		"convolvolus", "Convolvulus sp.",
		"convovulus", "Convolvulus sp.",
		"convululus", "Convolvulus sp.",
		"convulvolus", "Convolvulus sp.",
		"convulvulos", "Convolvulus sp.",
		"convulvulus", "Convolvulus sp.",
		"convulvulunge", "Convolvulus sp.",
		"convulvuos", "Convolvulus sp.",
		"convuvolus", "Convolvulus sp.",
		"comvolvoly", "Convolvulus sp.",
		"convul", "Convolvulus sp.",
		# "bremura" is Cynodon dactylon in the Bolivian records that give both names
		"cynodon dactylon", "Cynodon dactylon",
		"cynodon dactlon", "Cynodon dactylon",
		"cynodon daclyton", "Cynodon dactylon",
		"cynodon dectylan", "Cynodon dactylon",
		"cynodon doctylon", "Cynodon dactylon",
		"cynodon ductyton", "Cynodon dactylon",
		"cynodon dactylo", "Cynodon dactylon",
		"cynodom dactylon", "Cynodon dactylon",
		"cynodor dacty lon", "Cynodon dactylon",
		"cyanodon dactylon", "Cynodon dactylon",
		"c dactylon", "Cynodon dactylon",
		"daclylon", "Cynodon dactylon",
		"coquio cynodon dactilon", "Cynodon dactylon",
		"bremura cynodon dactilon", "Cynodon dactylon",
		"bremura cynodon doctilon", "Cynodon dactylon",
		"bremuna cynodon doctilon", "Cynodon dactylon",
		"bremura", "Cynodon dactylon",
		"bermuda glass", "Cynodon dactylon",
		"brmoda grass", "Cynodon dactylon",
		"cynodon", "Cynodon sp.",
		"cynadon", "Cynodon sp.",
		"cynodan", "Cynodon sp.",
		"cynoden", "Cynodon sp.",
		"cynodom", "Cynodon sp.",
		"cyperus difformis", "Cyperus difformis",
		"cyperus esculentus", "Cyperus esculentus",
		"coquito cyperus sculentes", "Cyperus esculentus",
		# "coquito" is Cyperus rotundus in the Bolivian records that give both names
		"cyperus rotundus", "Cyperus rotundus",
		"ciperus rotundus", "Cyperus rotundus",
		"cyperas rotundus", "Cyperus rotundus",
		"cyperous rotundus", "Cyperus rotundus",
		"cyperus rotandas", "Cyperus rotundus",
		"cyperus rotandus", "Cyperus rotundus",
		"cyperus rotondus", "Cyperus rotundus",
		"cyperus rotundas", "Cyperus rotundus",
		"syperus rotundus", "Cyperus rotundus",
		"cypoms soturdus", "Cyperus rotundus",
		"c rotundus", "Cyperus rotundus",
		"tiririca cyperus rotundus", "Cyperus rotundus",
		"tiririca cyperus rotundus l fam cyperaceae", "Cyperus rotundus",
		"tiririca cyperus rotundus farm cyperaceae", "Cyperus rotundus",
		"coquito cyperus rotundus", "Cyperus rotundus",
		"coquito cyperus rotandus", "Cyperus rotundus",
		"coquito ciperus rotundus", "Cyperus rotundus",
		"coquita cyperus rotundus", "Cyperus rotundus",
		"coquillo cyperus rotundus", "Cyperus rotundus",
		"bremura cyperus rotundus", "Cyperus rotundus",
		"coquito", "Cyperus rotundus",
		"coquillo", "Cyperus rotundus",
		"mutha", "Cyperus rotundus",
		"cyperus", "Cyperus sp.",
		"cyparus", "Cyperus sp.",
		"cyperns", "Cyperus sp.",
		"cyprus", "Cyperus sp.",
		"nutsedge", "Cyperus sp.",
		"nutsedges", "Cyperus sp.",
		"nut sedge", "Cyperus sp.",
		"nut sedges", "Cyperus sp.",
		"nut grass", "Cyperus sp.",
		"datura immoxia mill", "Datura innoxia",
		"descurainia sophia", "Descurainia sophia",
		"descurinia sophia", "Descurainia sophia",
		"descurinia sopha", "Descurainia sophia",
		"digera arvensis", "Digera arvensis",
		"digera arvenis", "Digera arvensis",
		"digera arvencis", "Digera arvensis",
		"digera arveries", "Digera arvensis",
		"digera arvireid", "Digera arvensis",
		"digera arumicen", "Digera arvensis",
		"digera armices", "Digera arvensis",
		"digera arnencis", "Digera arvensis",
		"digera ravensis", "Digera arvensis",
		"digeru arvensis", "Digera arvensis",
		"disera urvensis", "Digera arvensis",
		"ligera arvensis", "Digera arvensis",
		"sanguinalis digitaria", "Digitaria sanguinalis",
		"sanguinaria digitalis", "Digitaria sanguinalis",
		"digitaria", "Digitaria sp.",
		"ditritaria", "Digitaria sp.",
		"draitaris", "Digitaria sp.",
		"echinocloa colonum", "Echinochloa colona",
		"echinochloa crus galli", "Echinochloa crus-galli",
		"echinochloa crus gally", "Echinochloa crus-galli",
		"echinochloa cros galli", "Echinochloa crus-galli",
		"echinochloa cruz galli", "Echinochloa crus-galli",
		"echinochloa crusgalli", "Echinochloa crus-galli",
		"echinochioa crusgalli", "Echinochloa crus-galli",
		"echinochioa crisgalli", "Echinochloa crus-galli",
		"echinocloa crus galli", "Echinochloa crus-galli",
		"barnyard grass", "Echinochloa crus-galli",
		"echinochloa", "Echinochloa sp.",
		"echinochla", "Echinochloa sp.",
		"echinodiloa", "Echinochloa sp.",
		"bchinochloa", "Echinochloa sp.",
		"eleusine indica", "Eleusine indica",
		"elusine indica", "Eleusine indica",
		"eleusine", "Eleusine sp.",
		"eleugine", "Eleusine sp.",
		"elevsiase", "Eleusine sp.",
		"elymus", "Elymus sp.",
		"elynus", "Elymus sp.",
		"elynuy", "Elymus sp.",
		"elyrigia repens", "Elytrigia repens",
		"elytrigia", "Elytrigia sp.",
		"eragrostiz delianencis", "Eragrostis cilianensis",
		"eragrostis", "Eragrostis sp.",
		"erarostis", "Eragrostis sp.",
		"erogrostis", "Eragrostis sp.",
		"eragroztiz", "Eragrostis sp.",
		"eragrostriz", "Eragrostis sp.",
		"erigeron canadensis", "Erigeron canadensis",
		"erigon canadensis", "Erigeron canadensis",
		"euphorhia helioscopia", "Euphorbia helioscopia",
		"euphorbia hirta", "Euphorbia hirta",
		"euphorbiahirta", "Euphorbia hirta",
		"euphorbia mirta", "Euphorbia hirta",
		"enphorbia hirta", "Euphorbia hirta",
		"gupherbia hirta", "Euphorbia hirta",
		"uphorbia hirta", "Euphorbia hirta",
		"uphorbra hirta", "Euphorbia hirta",
		"usphorbia uirta", "Euphorbia hirta",
		"euphorbia", "Euphorbia sp.",
		"euphogibia", "Euphorbia sp.",
		"euphoria", "Euphorbia sp.",
		"fuphorbia", "Euphorbia sp.",
		"tuphoribia", "Euphorbia sp.",
		"fagopyrum esculentum", "Fagopyrum esculentum",
		"buckwheat", "Fagopyrum esculentum",
		"falopia convolvulus", "Fallopia convolvulus",
		"falopia convolvulus l a leil", "Fallopia convolvulus",
		"falopia convolvulus l a leie", "Fallopia convolvulus",
		"wild buckwheat", "Fallopia convolvulus",
		"wild buck wheat", "Fallopia convolvulus",
		"fumaria indica", "Fumaria indica",
		"fumaria officinalis", "Fumaria officinalis",
		"fumaria ifficinalis", "Fumaria officinalis",
		"fumaria officenalis", "Fumaria officinalis",
		"fumaria officinalies", "Fumaria officinalis",
		"fumaria offinalis", "Fumaria officinalis",
		"fumaria oficcinalis", "Fumaria officinalis",
		"funaria officinalis", "Fumaria officinalis",
		"fumaria parviflora", "Fumaria parviflora",
		# local names in Pakistan: shahtra (Fumaria), leh (Cirsium arvense), batho (Chenopodium album), senji (Melilotus), dumbi sitti (Phalaris minor)
		"shahtra", "Fumaria sp.",
		"galinsoga parviflora", "Galinsoga parviflora",
		"galineaga pasiflora", "Galinsoga parviflora",
		"galinsosa pariflora", "Galinsoga parviflora",
		"gallinsoga parviflora", "Galinsoga parviflora",
		"gallant soldier", "Galinsoga parviflora",
		"gallant soldies", "Galinsoga parviflora",
		"gallant soldier galinsoga parviflora", "Galinsoga parviflora",
		"galinsoga quedriradiate", "Galinsoga quadriradiata",
		"galium aparine", "Galium aparine",
		"galium aparime", "Galium aparine",
		"galium apparine", "Galium aparine",
		"galinm aparine", "Galium aparine",
		"galinum aparine", "Galium aparine",
		"gulinum aparine", "Galium aparine",
		"cleaver", "Galium aparine",
		"galium aparine l var tenerum", "Galium aparine var. tenerum",
		"galium aparaine l var tenerum", "Galium aparine var. tenerum",
		"calium tricornitum", "Galium tricornutum",
		"golium tricornifum", "Galium tricornutum",
		"glycyrrhiza glabra", "Glycyrrhiza glabra",
		# "polocote" is Helianthus annuus in the Mexican records that give both names
		"helianthus annus", "Helianthus annuus",
		"polocote helianthus annus", "Helianthus annuus",
		"polocote helianthus annuus", "Helianthus annuus",
		"polocoto helianthus sp", "Helianthus annuus",
		"polocote", "Helianthus annuus",
		"pelocate", "Helianthus annuus",
		"girasol", "Helianthus annuus",
		"girasol silvestre", "Helianthus annuus",
		"hordeum murinum", "Hordeum murinum",
		"hardeum spontaneum", "Hordeum spontaneum",
		"hardeum spontaneium", "Hordeum spontaneum",
		"hordea spontanea", "Hordeum spontaneum",
		"hordeum sponta", "Hordeum spontaneum",
		"morde spontes", "Hordeum spontaneum",
		"volunteer winter barley", "Hordeum vulgare",
		"justicia procumbens", "Justicia procumbens",
		"justicia procubens", "Justicia procumbens",
		"lactuca serriola", "Lactuca serriola",
		"prospis lagonychium farotum", "Lagonychium farctum",
		"lamium amplexicaule", "Lamium amplexicaule",
		"lamiun amplexicaule", "Lamium amplexicaule",
		"lantana camara", "Lantana camara",
		"lantane loneva", "Lantana camara",
		"launia nudicaulie", "Launaea nudicaulis",
		"laumia nudicaulis", "Launaea nudicaulis",
		"laumice nudicaulie", "Launaea nudicaulis",
		"lumina nudicaulie", "Launaea nudicaulis",
		"lolium multiflorum", "Lolium multiflorum",
		"lolium multi florum", "Lolium multiflorum",
		"lolium multiplorum", "Lolium multiflorum",
		"aceven lolium multiflorium", "Lolium multiflorum",
		"perennial rye grass", "Lolium perenne",
		"perennial ryegrass", "Lolium perenne",
		"lolium rigidum", "Lolium rigidum",
		"lolium temulentum", "Lolium temulentum",
		"lolium temelentum", "Lolium temulentum",
		"lolium temulatum", "Lolium temulentum",
		"lolium fenilitus", "Lolium temulentum",
		"folium temulentum", "Lolium temulentum",
		"l temulentum", "Lolium temulentum",
		"lolium", "Lolium sp.",
		"loluim", "Lolium sp.",
		"lolium triticum", "Lolium sp.",
		"ray grass", "Lolium sp.",
		"raygrass", "Lolium sp.",
		"ray glass", "Lolium sp.",
		"annual nye guass", "Lolium sp.",
		"ryegrass lolium", "Lolium sp.",
		"loliumtrifolium", "Lolium sp.;Trifolium sp.",
		"malva neglecta", "Malva neglecta",
		"common mallow malva neglecta", "Malva neglecta",
		"malva palviflora", "Malva parviflora",
		"malva pusilla", "Malva pusilla",
		"malva pusilla round leaved mallow", "Malva pusilla",
		"malva rotundifolia", "Malva rotundifolia",
		"dwarf mallow malva rotundifolia", "Malva rotundifolia",
		"malva", "Malva sp.",
		"malvastrum", "Malvastrum sp.",
		"ralvastrum", "Malvastrum sp.",
		"matricaria", "Matricaria sp.",
		"matricoria", "Matricaria sp.",
		"medicago denticulata", "Medicago denticulata",
		"medicago denticulatta", "Medicago denticulata",
		"medicapo denticulata", "Medicago denticulata",
		"medicapo denficultad", "Medicago denticulata",
		"medicago hespida", "Medicago hispida",
		"medicagohespida", "Medicago hispida",
		"medicago polymorpha", "Medicago polymorpha",
		"medicago", "Medicago sp.",
		"melilotus alba", "Melilotus albus",
		"melilothus alba", "Melilotus albus",
		"melilofum alba", "Melilotus albus",
		"melilipus alba", "Melilotus albus",
		"melitotus alba", "Melilotus albus",
		"melelotus alba", "Melilotus albus",
		"melelotus album", "Melilotus albus",
		"melelolus alba", "Melilotus albus",
		"melolotus alba", "Melilotus albus",
		"melidolus alba", "Melilotus albus",
		"meliofus alba", "Melilotus albus",
		"meliolam alba", "Melilotus albus",
		"metlelotusalba", "Melilotus albus",
		"metlelotus alba", "Melilotus albus",
		"white sweet clover", "Melilotus albus",
		"white sureet clover", "Melilotus albus",
		"whiete sweek dorce", "Melilotus albus",
		"melilotus indica", "Melilotus indicus",
		"melilotus indua", "Melilotus indicus",
		"melilotus lindica", "Melilotus indicus",
		"melitotus indica", "Melilotus indicus",
		"melitolus indica", "Melilotus indicus",
		"melitarus indica", "Melilotus indicus",
		"mepilotus indica", "Melilotus indicus",
		"meliloten andica", "Melilotus indicus",
		"melilotus parniflora sinjh", "Melilotus parviflorus",
		"singh melilotuspaniflora", "Melilotus parviflorus",
		"melilotus", "Melilotus sp.",
		"melitotus", "Melilotus sp.",
		"melilopes", "Melilotus sp.",
		"senji", "Melilotus sp.",
		"nicandra physalodes", "Nicandra physalodes",
		"nicandra physaloides", "Nicandra physalodes",
		"nicandra", "Nicandra sp.",
		"wicandra", "Nicandra sp.",
		"oxalis", "Oxalis sp.",
		"oxalis sp vinagrillo", "Oxalis sp.",
		# "double thorn" is Oxygonum sinuatum in Kenya
		"double thorn", "Oxygonum sinuatum",
		"souble thorn", "Oxygonum sinuatum",
		"panicum lavifolium", "Panicum laevifolium",
		"panicum miliaceum", "Panicum miliaceum",
		"panicum schinzii", "Panicum schinzii",
		"panicum", "Panicum sp.",
		"panicuim melanicum", "Panicum sp.",
		"panicium melanicum", "Panicum sp.",
		"papaver hybridum", "Papaver hybridum",
		"papver hybridum", "Papaver hybridum",
		"papaver rhoeas", "Papaver rhoeas",
		"papver rhoeas", "Papaver rhoeas",
		"papever rhoeas", "Papaver rhoeas",
		"papver", "Papaver sp.",
		"popaver", "Papaver sp.",
		"parthenium hysterophorus", "Parthenium hysterophorus",
		"parthenium hysterephorus", "Parthenium hysterophorus",
		"parthenium hysterophrus", "Parthenium hysterophorus",
		"parthenium hystherosphonum", "Parthenium hysterophorus",
		"parthenium hystherosphorum", "Parthenium hysterophorus",
		"partehenium hysterophorus", "Parthenium hysterophorus",
		"parthimum congrangres", "Parthenium hysterophorus",
		"kukngress", "Parthenium hysterophorus",
		"parthenium", "Parthenium sp.",
		"partheneum", "Parthenium sp.",
		"partheneium", "Parthenium sp.",
		"parthenema", "Parthenium sp.",
		"parthenicum", "Parthenium sp.",
		"partenium", "Parthenium sp.",
		"parhenium", "Parthenium sp.",
		"parlkenium", "Parthenium sp.",
		"phaternihum", "Parthenium sp.",
		"paspalum", "Paspalum sp.",
		"paspalus", "Paspalum sp.",
		"paspal", "Paspalum sp.",
		"paspa", "Paspalum sp.",
		"paspalum d", "Paspalum sp.",
		"paspalum sp grama", "Paspalum sp.",
		"paspalum grama", "Paspalum sp.",
		"paspalum sp gramal", "Paspalum sp.",
		"pennisetum clandestinum", "Pennisetum clandestinum",
		"pennicetum clandestinum", "Pennisetum clandestinum",
		"pennicotum clandestinum", "Pennisetum clandestinum",
		"phalaris minor", "Phalaris minor",
		"phalarisminor", "Phalaris minor",
		"phalaris menir", "Phalaris minor",
		"phalaris mionor", "Phalaris minor",
		"phalaris monor", "Phalaris minor",
		"phalamis minor", "Phalaris minor",
		"phalarus minor", "Phalaris minor",
		"phalarus moinor", "Phalaris minor",
		"phalasis minor", "Phalaris minor",
		"phaliris minor", "Phalaris minor",
		"phaloris minor", "Phalaris minor",
		"phalorons minor", "Phalaris minor",
		"phalris minor", "Phalaris minor",
		"phahris minor", "Phalaris minor",
		"phaseolum minor", "Phalaris minor",
		"phaseolus minor", "Phalaris minor",
		"phaseostin minor", "Phalaris minor",
		"phatires minor", "Phalaris minor",
		"philaris minor", "Phalaris minor",
		"philaris minir", "Phalaris minor",
		"philarous minor", "Phalaris minor",
		"philarus minor", "Phalaris minor",
		"philovasminor", "Phalaris minor",
		"phlaris minor", "Phalaris minor",
		"phlarisminor", "Phalaris minor",
		"pholaris minor", "Phalaris minor",
		"pholoris minor", "Phalaris minor",
		"phyalaris minor", "Phalaris minor",
		"phylaris minor", "Phalaris minor",
		"phylaris monor", "Phalaris minor",
		"p minor", "Phalaris minor",
		"p mirror", "Phalaris minor",
		"chalaris minor", "Phalaris minor",
		"falaris minor", "Phalaris minor",
		"falaris minar", "Phalaris minor",
		"falaris minner", "Phalaris minor",
		"faleris minor", "Phalaris minor",
		"fataris minor", "Phalaris minor",
		"fibularis firror", "Phalaris minor",
		"filaris minor", "Phalaris minor",
		"films ininor", "Phalaris minor",
		"filoris minor", "Phalaris minor",
		"filoris monor", "Phalaris minor",
		"flaris minor", "Phalaris minor",
		"flarous minor", "Phalaris minor",
		"folaris minor", "Phalaris minor",
		"phalacon misc", "Phalaris minor",
		"dumbi sitti", "Phalaris minor",
		"phalaris", "Phalaris sp.",
		"falaris", "Phalaris sp.",
		"pholaris", "Phalaris sp.",
		"canary grass", "Phalaris sp.",
		"canery grass", "Phalaris sp.",
		"alpistera", "Phalaris sp.",
		"alpistillo", "Phalaris sp.",
		"phleam pratensel", "Phleum pratense",
		"phleum", "Phleum sp.",
		"phbeum", "Phleum sp.",
		"phisalis angulata", "Physalis angulata",
		"physalis heterophylla", "Physalis heterophylla",
		"physalis minima", "Physalis minima",
		"physoks minima", "Physalis minima",
		"plantago major", "Plantago major",
		"poa annua", "Poa annua",
		"poa annua poa", "Poa annua",
		"poaann", "Poa annua",
		"pova girass", "Poa sp.",
		"powa", "Poa sp.",
		"polygonum aviculare", "Polygonum aviculare",
		"polygonim aviculare", "Polygonum aviculare",
		"poligonum aviculare", "Polygonum aviculare",
		"knotgrass poligonium aviculare", "Polygonum aviculare",
		"wire weed", "Polygonum aviculare",
		"polygonum convolvulus", "Polygonum convolvulus",
		"polygrum convolvulus", "Polygonum convolvulus",
		"p convolvulus", "Polygonum convolvulus",
		"polygonum hydropiper", "Polygonum hydropiper",
		"polygonium hydropiper", "Polygonum hydropiper",
		"polygonum nepalense", "Polygonum nepalense",
		"polygonum nepalensi", "Polygonum nepalense",
		"polyponum nepalensis", "Polygonum nepalense",
		"poliganum nepalense", "Polygonum nepalense",
		"poliganum nepalense corazon herido", "Polygonum nepalense",
		"poligonum nepalense corazon herido", "Polygonum nepalense",
		"poligranum nepalense corazon herido", "Polygonum nepalense",
		"poliganum corazon herido", "Polygonum nepalense",
		"polipanum nepalense", "Polygonum nepalense",
		"polygonum orientale", "Polygonum orientale",
		"polygonum pensylvanicum", "Polygonum pensylvanicum",
		"polygonum persicaria", "Polygonum persicaria",
		"polygonum persicoria", "Polygonum persicaria",
		"polygonum", "Polygonum sp.",
		"polypogon monspeliensis", "Polypogon monspeliensis",
		"polipogon monspeliensis", "Polypogon monspeliensis",
		"polypogon monspelien", "Polypogon monspeliensis",
		"polypogon monspeliens", "Polypogon monspeliensis",
		"polypogon monspelier", "Polypogon monspeliensis",
		"polypogon monspoliensis", "Polypogon monspeliensis",
		"polypogon monspdiem", "Polypogon monspeliensis",
		"polypogon momspelien", "Polypogon monspeliensis",
		"polypogon monepeliens", "Polypogon monspeliensis",
		"polypogon mosnpelien", "Polypogon monspeliensis",
		"polypogon mospelien", "Polypogon monspeliensis",
		"polypogon mospefieresis", "Polypogon monspeliensis",
		"polypogon manspeliensis", "Polypogon monspeliensis",
		"polypogon manspellen", "Polypogon monspeliensis",
		"polypogom monosp", "Polypogon monspeliensis",
		"polypogon", "Polypogon sp.",
		"polypogan", "Polypogon sp.",
		"polypogen", "Polypogon sp.",
		"portulaca oleracea", "Portulaca oleracea",
		"portulala olaracea", "Portulaca oleracea",
		"portulaco alapacea", "Portulaca oleracea",
		"poztulaca olezacea", "Portulaca oleracea",
		"portulaca", "Portulaca sp.",
		"portulac", "Portulaca sp.",
		"portulacea", "Portulaca sp.",
		"portulala", "Portulaca sp.",
		"dortulac", "Portulaca sp.",
		"raphanus raphanistrum", "Raphanus raphanistrum",
		"raphanus raphamifrum", "Raphanus raphanistrum",
		"rapharus rapamistrum", "Raphanus raphanistrum",
		"rhapanus raphanistrum", "Raphanus raphanistrum",
		"rhaphanus raphanistrum", "Raphanus raphanistrum",
		"raphanus raphanistrum rabano", "Raphanus raphanistrum",
		"raphanus", "Raphanus sp.",
		"raphanus r", "Raphanus sp.",
		"wild white radish", "Raphanus sp.",
		"rumex dentatus", "Rumex dentatus",
		"rumex dantatus", "Rumex dentatus",
		"rumex dentativ", "Rumex dentatus",
		"rheumex nepalens", "Rumex nepalensis",
		"rumex optusifolius", "Rumex obtusifolius",
		"rumex optusifolins", "Rumex obtusifolius",
		"rumex opturifolius", "Rumex obtusifolius",
		"rumex", "Rumex sp.",
		"romex retroflex", "Rumex sp.",
		"romex retroplex", "Rumex sp.",
		"romex retlopex", "Rumex sp.",
		"romero yeltrofex", "Rumex sp.",
		"sacchrum spp reed grass", "Saccharum sp.",
		"sacchrum spp red grass", "Saccharum sp.",
		"scirpus grassus", "Scirpus grossus",
		"rye", "Secale cereale",
		# commonly used for S. pumila
		"setaria glauca", "Setaria glauca",
		"seteria glauca", "Setaria glauca",
		"setaria viridis", "Setaria viridis",
		"set viridis", "Setaria viridis",
		"stetoria viridis", "Setaria viridis",
		"green foxtail", "Setaria viridis",
		"green fox tail", "Setaria viridis",
		"greenfox taill", "Setaria viridis",
		"setaria", "Setaria sp.",
		"selaria", "Setaria sp.",
		"letaria", "Setaria sp.",
		"silene inflata", "Silene inflata",
		"silybum marianum", "Silybum marianum",
		"silibum marianum", "Silybum marianum",
		"silubum marianum", "Silybum marianum",
		"sinapis alba", "Sinapis alba",
		"sinapis arvensis", "Sinapis arvensis",
		"sinfapis arvensis", "Sinapis arvensis",
		"sihapis arvensis", "Sinapis arvensis",
		"shfapis arvensis", "Sinapis arvensis",
		"sinapsis arvensis", "Sinapis arvensis",
		"sinapsis ervensis", "Sinapis arvensis",
		"snapsis arvensis", "Sinapis arvensis",
		"snapsis ervansis", "Sinapis arvensis",
		"snapsis ervensis", "Sinapis arvensis",
		"trompillo solanum eleagnifolium", "Solanum elaeagnifolium",
		"trompillo solonum elegnifolium", "Solanum elaeagnifolium",
		"trompillo", "Solanum elaeagnifolium",
		"solanum nigrum", "Solanum nigrum",
		"solanum nigram", "Solanum nigrum",
		"solanum nigsum", "Solanum nigrum",
		"solanum nigra", "Solanum nigrum",
		"salanum nigra", "Solanum nigrum",
		"salanum nigrum", "Solanum nigrum",
		"salunum nigra", "Solanum nigrum",
		"solanum", "Solanum sp.",
		"nightshade", "Solanum sp.",
		"sonchus arvensis", "Sonchus arvensis",
		"sonehus arvensis", "Sonchus arvensis",
		"sorchus arvensis", "Sonchus arvensis",
		"perennial field s arvensi", "Sonchus arvensis",
		"sonchus asper", "Sonchus asper",
		"sonchus", "Sonchus sp.",
		"sanchus", "Sonchus sp.",
		"sorghum halepense", "Sorghum halepense",
		"johnson grass", "Sorghum halepense",
		"zacate johnson", "Sorghum halepense",
		"zacate johson sorghum halepense", "Sorghum halepense",
		"sudan grass", "Sorghum drummondii",
		"sorgo forrajero sudan grass", "Sorghum drummondii",
		"wild sorghum narrow leaf", "Sorghum sp.",
		"spergula arvensis", "Spergula arvensis",
		"spergula arveulis", "Spergula arvensis",
		"spengula arvaesis", "Spergula arvensis",
		"sperpula arvensis", "Spergula arvensis",
		"stachys annua", "Stachys annua",
		"stellaria media", "Stellaria media",
		"stellaria media chick weed", "Stellaria media",
		# "Mexican marigold" (Kenya) and "khaki bush" or "khaki weed" (southern Africa)
		"mexican marigold", "Tagetes minuta",
		"khaki weed", "Tagetes minuta",
		"khaki bush", "Tagetes minuta",
		"khali bush", "Tagetes minuta",
		"taraxacum officinale", "Taraxacum officinale",
		"taraxacum afficinale", "Taraxacum officinale",
		"taraxacum", "Taraxacum sp.",
		"taraxocum", "Taraxacum sp.",
		"taroxocum", "Taraxacum sp.",
		"thlaspi arvense", "Thlaspi arvense",
		"titonia tubacformis", "Tithonia tubaeformis",
		"tithonia", "Tithonia sp.",
		"tribulus terrestris", "Tribulus terrestris",
		"tribulus terristris", "Tribulus terrestris",
		"tribulus fesse strics", "Tribulus terrestris",
		"tribulas terrestris", "Tribulus terrestris",
		"tribulas terreglerris", "Tribulus terrestris",
		"tribules terrestris", "Tribulus terrestris",
		"tribulan terrestris", "Tribulus terrestris",
		"tribalas terrestris", "Tribulus terrestris",
		"triberlus terrerris", "Tribulus terrestris",
		"tribulas carismas", "Tribulus sp.",
		"trifolium", "Trifolium sp.",
		"clover", "Trifolium sp.",
		"veronica agristis", "Veronica agrestis",
		"veronica haederifolia", "Veronica hederifolia",
		"veronica haederofolia", "Veronica hederifolia",
		"veronica haederofonia", "Veronica hederifolia",
		"veronica headerifolia", "Veronica hederifolia",
		"veronica persica", "Veronica persica",
		"veronica", "Veronica sp.",
		"vicia sativa", "Vicia sativa",
		"vicia sativ", "Vicia sativa",
		"vicia saliva", "Vicia sativa",
		"vicea sativa", "Vicia sativa",
		"vicia", "Vicia sp.",
		"wild vetch", "Vicia sp.",
		"xanthium brasilicum", "Xanthium brasilicum",
		"xanthium strumarium", "Xanthium strumarium",
		"xantrhium strumarium", "Xanthium strumarium",
		"xanthium", "Xanthium sp.",
		"xanthium s p", "Xanthium sp.",
		"xant hium", "Xanthium sp.",
		"xantium", "Xanthium sp.",
		"xenthium", "Xanthium sp.",
		"xentuhium", "Xanthium sp.",
		"xhantium", "Xanthium sp.",
		"que emergio del ciclo anterior", "Zea mays",
		"acmella", "Acmella sp.",
		# groups of weeds
		"broad leaf weeds", "broadleaf",
		"broad leaf weed", "broadleaf",
		"broad leaf", "broadleaf",
		"broad leaves", "broadleaf",
		"broad leaved weeds", "broadleaf",
		"broad leaves weeds", "broadleaf",
		"braod leaved weeds", "broadleaf",
		"bradleafed wees", "broadleaf",
		"broad seaved weeds", "broadleaf",
		"broad lowed weeds", "broadleaf",
		"broadleafed weeds", "broadleaf",
		"broadleafed", "broadleaf",
		"wide leaf weed", "broadleaf",
		"wide leaf", "broadleaf",
		"wide leab", "broadleaf",
		"wide weed", "broadleaf",
		"wide weeds", "broadleaf",
		"wide", "broadleaf",
		"malezas de hoja ancha", "broadleaf",
		"maleza de hoja ancha", "broadleaf",
		"broad and narrow leafed weeds", "broadleaf;grass",
		"broad and narrow leaves", "broadleaf;grass",
		"broad and narrowleafed", "broadleaf;grass",
		"broad and narrowleafed weeds", "broadleaf;grass",
		"broadleafed and narrowleafed weed", "broadleaf;grass",
		"grass", "grass",
		"grasses", "grass",
		"granes", "grass",
		"grass weeds", "grass",
		"annual grasses", "grass",
		"weed is grasses", "grass",
		"naroow leaves", "grass",
		"graminea", "grass",
		"gramineas", "grass",
		"gramineae", "grass",
		"graminea cabrestillo", "grass",
		"pastos", "grass",
		"pastos gramineas", "grass",
		"poaceae", "grass",
		"malezas de hoja angosta", "grass",
		"maleza de hoja angosta", "grass",
		"grass species", "grass",
		"grass spp", "grass",
		"sedge", "sedge",
		"sedges", "sedge",
		"sedeges", "sedge",
		"cyperaceas", "sedge",
		"coquito ciperacea", "sedge",
		# common names that do not identify a genus with certainty
		"wild mustard", "unidentified broadleaf",
		"wild mustared", "unidentified broadleaf",
		"kober mustard", "unidentified broadleaf",
		"mostaza", "unidentified broadleaf",
		"bin weed", "unidentified broadleaf",
		"bind weed", "unidentified broadleaf",
		"bindweed", "unidentified broadleaf",
		"bindweel", "unidentified broadleaf",
		"bird wead", "unidentified broadleaf",
		"binding weeds", "unidentified broadleaf",
		"brinding weeds", "unidentified broadleaf",
		"buiding weeds", "unidentified broadleaf",
		"field thistle", "unidentified broadleaf",
		"different types of thietle", "unidentified broadleaf",
		"corn byne", "unidentified broadleaf",
		"deadly night shade", "unidentified broadleaf",
		"russian pigweed", "unidentified broadleaf",
		"wild pea", "unidentified broadleaf",
		"wild palak", "unidentified broadleaf",
		"wild spinach", "unidentified broadleaf",
		"wild spinnach", "unidentified broadleaf",
		"palak", "unidentified broadleaf",
		"shepp surel", "unidentified broadleaf",
		"shepp sorred", "unidentified broadleaf",
		"shepp sovrel", "unidentified broadleaf",
		"ship sorvel", "unidentified broadleaf",
		"sleep sorvel", "unidentified broadleaf",
		"quelite", "unidentified broadleaf",
		"quelites", "unidentified broadleaf",
		"borraja", "unidentified broadleaf",
		"amargosa", "unidentified broadleaf",
		"chayotillo", "unidentified broadleaf",
		"quesito", "unidentified broadleaf",
		"malvaceas", "unidentified broadleaf",
		"malvaceae plants", "unidentified broadleaf",
		"convolvulacea camotilla", "unidentified broadleaf",
		"convolvulaceae", "unidentified broadleaf",
		"chenopodiaceae", "unidentified broadleaf",
		"chenopodiseae", "unidentified broadleaf",
		"chenopodeaceas", "unidentified broadleaf",
		# as above, for grasses
		"couch grass", "unidentified grass",
		"coach grass", "unidentified grass",
		"coucherss", "unidentified grass",
		"cover grass", "unidentified grass",
		"scutch grass", "unidentified grass",
		"foxtail", "unidentified grass",
		"fox tail", "unidentified grass",
		"fax tail", "unidentified grass",
		"foxfail", "unidentified grass",
		"red grass", "unidentified grass",
		"yenka grass", "unidentified grass",
		"blank grass", "unidentified grass",
		"vine yeard grass", "unidentified grass",
		"grama", "unidentified grass",
		"z gramilla", "unidentified grass",
		"z granilla", "unidentified grass",
		"zacate", "unidentified grass",
		# not identified; kept as in the source
		"shaknate", "shaknate",
		"chicay", "chicay",
		"date cascata", "date;cascata",
		"selana sp", "selana sp.",
		# words that do not say which weeds there were
		"control of narrow and broad leaf", NA,
		"no weed problem was identifed", NA,
		"weeding date", NA,
		"against broad leave weeds", NA,
		"las malezas de hoja ancha y angosta", NA,
		"malezas de hoja ancha y angosta", NA
	))

	x <- tolower(x)
	u <- unique(x[!is.na(x)])
	if (length(u) == 0) return(x)
	key <- trimws(gsub("[[:punct:][:space:]]+", " ", u, perl=TRUE))
	variant <- m[order(-nchar(m[,1])), 1]
	pattern <- paste0("(?<![^ ])(", paste(variant, collapse="|"), ")(?![^ ])")
	found <- regmatches(key, gregexpr(pattern, key, perl=TRUE))
	nms <- sapply(found, function(i) {
		v <- unlist(strsplit(m[match(i, m[,1]), 2], ";"))
		paste(unique(v[!is.na(v)]), collapse=";")
	})
	nms[nms == ""] <- NA
	nms[match(x, u)]
}


# major_weed_species has remarks such as "no weed problem" or "controlled by weedicide".
# Use these for weed_severity, herbicide_used, weeding_done and weeding_times, if the source has no other value.
# Remarks about other things (diseases, weather) and "not applicable" are not used
weed_remarks <- function(d, x) {
	x <- trimws(gsub("[[:punct:][:space:]]+", " ", tolower(x), perl=TRUE))
	x[is.na(x) | !is.na(d$weed_species)] <- ""

	fill <- function(d, v, i, value) {
		i <- which(i)
		if (!is.null(d[[v]])) i <- i[is.na(d[[v]][i]) | (d[[v]][i] == "")]
		if (length(i) > 0) d[i, v] <- value
		d
	}

	none <- grepl("^(no|none|nil|sin|nose|ningun|nungun|not wed|not problematic|weed free|there (is|was|wan) (no|not)|we didn ?t|we have not)( |$)", x) & !grepl("severe|gran problema|identificaron", x)
	none <- none | grepl("weeds had no problem|sin problemas de malezas|weed problem was not occured|no weed problem was identifed", x)
	d <- fill(d, "weed_severity", none, "none")
	d <- fill(d, "weed_severity", grepl("^trace", x), "traces")
	d <- fill(d, "weed_severity", grepl("^slight", x), "slight")
	d <- fill(d, "weed_severity", grepl("^moderat|^it was moderate|weed problem (is |was )?moderate|problem of weed was moderate", x) & !grepl("infection", x), "moderate")
	d <- fill(d, "weed_severity", grepl("^(severe|sevsre)$|severe weed problem|weed problem severe|weeds? were severe", x) & !grepl("^no ", x), "severe")

	herb <- grepl("herbicid|weedic|needicide|voeedlc1des|weed ?cicle|weedline|chemical|chemicial|2 4 ?d|clodinafop|clodinofop|buctril|atrazina", x)
	nherb <- grepl("sin herbicidas", x)
	d <- fill(d, "herbicide_used", herb & !nherb & !grepl("residualidad", x), TRUE)
	d <- fill(d, "herbicide_used", nherb, FALSE)

	weeding <- grepl("weedings?( |$)|weendings|hoed|by hands|hand control|manually|mechanical|physically", x) & !grepl("weeding by herbicid", x)
	d <- fill(d, "weeding_done", weeding, TRUE)
	d <- fill(d, "weeding_times", weeding & grepl("^one ", x), 1L)
	d <- fill(d, "weeding_times", weeding & grepl("^two ", x), 2L)
	d <- fill(d, "weeding_times", weeding & grepl("^three ", x), 3L)
	d
}


# raw, loc, env: tables as in the RawData, Loc_data and EnvData files. env can be NULL
# geno: table with Cid, Sid, selection_history and variety_doi, or NULL
standardize_wheat <- function(raw, loc, env, geno=NULL) {

	# Entry and selection_history are only in the tables made by read_wheat_means
	vars <- intersect(c('Trait.name', 'Value', 'Trial.name', 'Occ', 'Loc_no', 'Country', 'Loc_desc', 'Cycle', 'Cid', 'Sid', 'Gen_name', 'Rep', 'Sub_block', 'Plot', 'Entry', 'selection_history'), colnames(raw))
	raw <- raw[, vars, drop=FALSE]

	raw$Value <- trimws(as.character(raw$Value))
	raw$Value[raw$Value %in% c("-", ".", "", "NORMAL", "SPARSE", "MIX", "DENSE")] <- NA
	raw$Value[grep("\\+|\\*|-|/|B|R", raw$Value)] <- NA
	raw$Value[raw$Value == "FALSE"] <- 0
	raw$Value <- as.numeric(raw$Value)
	raw <- raw[!(is.na(raw$Trait.name) | is.na(raw$Value)), ]

	i <- colSums(!is.na(raw))
	raw <- raw[, i > 0, drop=FALSE]
	grp_vars <- setdiff(colnames(raw), c("Trait.name", "Value"))
	for (v in grp_vars) {
		# for aggregate cannot have NAs
		raw[[v]] <- as.character(raw[[v]])
		raw[[v]][is.na(raw[[v]]) | trimws(raw[[v]]) == ""] <- "-99"
	}

	raw <- aggregate(Value ~ ., data=raw, mean, na.rm=FALSE)
	raw <- reshape(raw, idvar=grp_vars, timevar = "Trait.name", direction = "wide")
	colnames(raw) <- gsub("^Value\\.", "", colnames(raw))
	for (v in grp_vars) {
		raw[[v]][raw[[v]] == "-99"] <- NA_character_
	}
	if ("Loc_no" %in% colnames(raw)) raw$Loc_no <- as.character(raw$Loc_no)

	loc$latitude <- loc$Lat_degress + loc$Lat_minutes / 60
	loc$longitude <- loc$Long_degress + loc$Long_minutes / 60
	
	W <- grep("W", loc$Longitud, ignore.case=TRUE)
	loc$longitude[W] <- -loc$longitude[W]
	S <- grep("S", loc$Latitud, ignore.case=TRUE)
	loc$latitude[S] <- -loc$latitude[S]
	loc$elevation <- if ("Altitude" %in% colnames(loc)) as.numeric(loc$Altitude) else NA_real_
	loc$Loc_no <- as.character(loc$Loc_no)
	loc_m <- loc[!duplicated(loc$Loc_no), c("Loc_no", "longitude", "latitude", "elevation")]
	
	# Merge raw and loc tables to get latlon and elevation
	raw <- merge(raw, loc_m, by = "Loc_no", all.x = TRUE)
	if (!is.null(geno) && all(c("Cid", "Sid") %in% colnames(raw))) {
		raw <- merge(raw, geno, by = c("Cid", "Sid"), all.x = TRUE)
	}

	if (is.null(env)) {
		r <- raw
	} else {
		envvars <- intersect(c('Trait.name', 'Value', 'Trial.name', 'Occ', 'Loc_no', 'Country', 'Cycle'), colnames(env))
		env <- unique(env[, envvars, drop=FALSE])
		env_idvars <- setdiff(envvars, c("Trait.name", "Value"))
		for (v in env_idvars) {
			env[[v]] <- as.character(env[[v]])
			env[[v]][is.na(env[[v]]) | trimws(env[[v]]) == ""] <- "-99"
		}
		# take the first in case of duplicates
		env <- aggregate(Value ~ ., data=env, \(i) i[1])
		env <- reshape(env, idvar=env_idvars, timevar = "Trait.name", direction = "wide")
		colnames(env) <- gsub("^Value\\.", "", colnames(env))
		for (v in env_idvars) {
			env[[v]][env[[v]] == "-99"] <- NA_character_
		}

		by_env <- intersect(c("Country", "Loc_no", "Trial.name", "Occ", "Cycle"), intersect(colnames(raw), colnames(env)))
		r <- merge(raw, env, by = by_env, all.x = TRUE)
	}
	colnames(r) <- tolower(colnames(r))
	
	r <- r[!grepl("null", r$country, ignore.case=TRUE), ]

	vname <- trimws(as.character(r$gen_name))
	vname[vname == ""] <- NA_character_
	vcode <- if (!is.null(r$selection_history)) ifelse(!is.na(r$selection_history) & nzchar(r$selection_history), r$selection_history, vname) else vname

	d <- data.frame(
		crop = "wheat",
		yield_part = "grain",
		on_farm = FALSE,
		is_survey = FALSE,
		trial_id = if (!is.null(r$occ)) paste(r$trial.name, r$occ, sep="_") else as.character(r$trial.name),
		country = carobiner::fix_name(r$country, "title"),
		location = gsub(" - ", ", ", r$loc_desc),
		rep = if (is.null(r$rep)) NA_integer_ else as.integer(r$rep),
		variety = vname,
		variety_code = vcode,
		longitude = r$longitude,
		latitude = r$latitude,
		stringsAsFactors = FALSE
	)
	if (any(grepl("/", vname, fixed=TRUE), na.rm=TRUE)) {
		d$variety_pedigree <- ifelse(grepl("/", vname, fixed=TRUE), vname, NA_character_)
	}
	if (!is.null(r$variety_doi) && any(!is.na(r$variety_doi))) {
		d$variety_doi <- r$variety_doi
	}
	if (!is.null(r$plot) && any(!is.na(r$plot))) {
		d$plot_id <- as.character(r$plot)
	}
	if (!is.null(r$sub_block) && any(!is.na(r$sub_block))) {
		d$block_id <- as.character(r$sub_block)
	}
	elev <- r$elevation
	if (!is.null(r$`gps altitude`)) {
		gelev <- as.numeric(r$`gps altitude`)
		elev[is.na(elev)] <- gelev[is.na(elev)]
	}
	elev[elev < -200 | elev > 5000] <- NA_real_
	if (any(!is.na(elev))) d$elevation <- elev

	if (!is.null(r$grain_yield)) d$yield <- as.numeric(r$grain_yield) * 1000
	if (!is.null(r$above_ground_biomass)) {
		d$y_total <- as.numeric(r$above_ground_biomass) * 1000
	}
	if (!is.null(r$harvest_index)) {
		hi <- as.numeric(r$harvest_index)
		hi[hi < 0 | hi > 100] <- NA_real_
		if (any(!is.na(hi))) d$harvest_index <- hi
	}
	if (!is.null(r$spikes_m2)) {
		sdens <- as.numeric(r$spikes_m2) * 10000
		sdens[sdens <= 0] <- NA_real_
		if (any(!is.na(sdens))) d$head_density <- sdens
	}
	if (!is.null(r$`grains/spike`)) {
		gps <- as.numeric(r$`grains/spike`)
		gps[gps < 0] <- NA_real_
		if (any(!is.na(gps))) d$grains_per_spike <- gps
	}
	if (!is.null(r$`germination_%`)) {
		gchr <- tolower(trimws(as.character(r$`germination_%`)))
		gchr[gchr %in% c("", "-", ".", "good", "poor", "fair", "normal", "bad", "medium", "average", "low", "high", "excellent", "very good", "very poor", "sparse", "dense", "yes", "no", "unknown")] <- NA_character_
		germ <- as.numeric(gchr)
		germ[germ < 0 | germ > 100] <- NA_real_
		if (any(!is.na(germ))) d$germination_rate <- germ
	}
	if (!is.null(r$lodging_percent_harvested_area)) {
		lodg <- as.numeric(r$lodging_percent_harvested_area)
		lodg[lodg < 0 | lodg > 100] <- NA_real_
		if (any(!is.na(lodg))) d$stalk_lodging <- ifelse(is.na(lodg), NA_character_, paste0(lodg, "%"))
	}
	if (!is.null(r$grain_protein)) {
		gp <- as.numeric(r$grain_protein)
		gp[gp <= 0 | gp > 60] <- NA_real_
		if (any(!is.na(gp))) d$grain_protein <- gp
	}
	if (!is.null(r$chlorophyll)) {
		spad <- as.numeric(r$chlorophyll)
		spad[spad <= 0] <- NA_real_
		if (any(!is.na(spad))) d$SPAD <- spad
	}
	if (!is.null(r$`canopy temperature`)) {
		ct <- as.numeric(r$`canopy temperature`)
		ct[ct < -5 | ct > 60] <- NA_real_
		if (any(!is.na(ct))) d$canopy_temperature <- ct
	}
	if (!is.null(r$`normalized difference vegetation index`)) {
		ndvi <- as.numeric(r$`normalized difference vegetation index`)
		ndvi[!is.na(ndvi) & ndvi > 1 & ndvi <= 100] <- ndvi[!is.na(ndvi) & ndvi > 1 & ndvi <= 100] / 100
		ndvi[ndvi < 0 | ndvi > 1] <- NA_real_
		if (any(!is.na(ndvi))) d$NDVI <- ndvi
	}

	if (!is.null(r$sowing_date)) {
		d$planting_date = as.Date(r$sowing_date, "%b %d %Y")
	} else {
		d$planting_date <- NA
	}

	rain_v <- rep(NA_real_, nrow(r))
	if (!is.null(r$precipitation_on_crop)) {
		v <- as.numeric(r$precipitation_on_crop)
		rain_v <- v
	}
	if (!is.null(r$precipitation_from_sowing_to_maturity)) {
		v <- as.numeric(r$precipitation_from_sowing_to_maturity)
		rain_v[is.na(rain_v)] <- v[is.na(rain_v)]
	}
	rain_v[rain_v < 0 | rain_v > 10000] <- NA_real_
	if (any(!is.na(rain_v))) d$rain <- rain_v

	irr_v <- rep(NA_real_, nrow(r))
	if (!is.null(r$estimate_of_total_water_applied_by_irrigation)) {
		v <- as.numeric(r$estimate_of_total_water_applied_by_irrigation)
		v[v < 0 | v > 5000] <- NA_real_
		irr_v <- v
	}
	if (!is.null(r$pre_sowing_irrigation) || !is.null(r$irrigation_after_sowing)) {
		p1 <- if (!is.null(r$pre_sowing_irrigation)) as.numeric(r$pre_sowing_irrigation) else rep(NA_real_, nrow(r))
		p2 <- if (!is.null(r$irrigation_after_sowing)) as.numeric(r$irrigation_after_sowing) else rep(NA_real_, nrow(r))
		p1[p1 < 0 | p1 > 5000] <- NA_real_
		p2[p2 < 0 | p2 > 5000] <- NA_real_
		psum <- ifelse(is.na(p1) & is.na(p2), NA_real_, ifelse(is.na(p1), 0, p1) + ifelse(is.na(p2), 0, p2))
		irr_v[is.na(irr_v)] <- psum[is.na(irr_v)]
	}
	if (any(!is.na(irr_v))) d$irrigation_amount <- irr_v

	irn1 <- r$number_pre_sowing_irrigations
	irn2 <- r$number_post_sowing_irrigations
	if (!is.null(irn1) | !is.null(irn2)) {
		if (is.null(irn1)) irn1 <- 0
		if (is.null(irn2)) irn2 <- 0
		d$irrigation_number <- as.integer(irn1) + as.integer(irn2)
		d$irrigation_number[d$irrigation_number > 50] <- NA
	}
	
	if (!is.null(r$emergence_date)) {
		d$emergence_date <- as.character(as.Date(r$emergence_date, "%b %d %Y"))
	}

	if (!is.null(r$harvest_starting_date)) {
		d$harvest_date <- as.Date(r$harvest_starting_date, "%b %d %Y")
	} else if (!is.null(r$harvest_finishing_date)){
		d$harvest_date <- as.Date(r$harvest_finishing_date, "%b %d %Y")
	}
	
	d$heading_days <- r$days_to_heading
	if (!is.null(d$harvest_date)) {
		if (!is.null(d$heading_days)) {
			d$heading_days[d$heading_days == 0] <- NA
			season <- as.numeric(d$harvest_date - d$planting_date)	
			h <- which((d$heading_days > 150) & (d$heading_days > (season + 15)))
			d$heading_days[h] <- NA
		}
		d$harvest_date <- as.character(d$harvest_date)
	}
	d$planting_date <- as.character(d$planting_date)
	i <- is.na(d$planting_date)
	d$planting_date[i] <- as.character(r$cycle[i])

	d$maturity_days <- r$days_to_maturity
		
	if (is.null(r$irrigated))  {
		d$irrigated <- as.logical(NA)	
	} else {
		irr_chr <- tolower(trimws(as.character(r$irrigated)))
		d$irrigated <- ifelse(irr_chr == "yes", TRUE, ifelse(irr_chr == "no", FALSE, NA))
	}

	if (is.null(r$space_btn_rows_sown)) {
		d$row_spacing <- as.numeric(NA)	
	} else {
		d$row_spacing <- as.numeric(r$space_btn_rows_sown)
		d$row_spacing[d$row_spacing <= 0] <- NA
	}
	if (!is.null(r$length_of_rows_sown)) {
		plen <- as.numeric(r$length_of_rows_sown)
		plen[plen < 0.1 | plen > 100] <- NA_real_
		if (any(!is.na(plen))) d$plot_length <- plen
	}
	parea <- if (!is.null(r$area_sown_bed_plot_m2)) as.numeric(r$area_sown_bed_plot_m2) else rep(NA_real_, nrow(r))
	if (!is.null(r$length_of_rows_sown) && !is.null(r$no_of_rows_sown) && !is.null(r$space_btn_rows_sown)) {
		calc_pa <- as.numeric(r$length_of_rows_sown) * as.numeric(r$no_of_rows_sown) * as.numeric(r$space_btn_rows_sown) / 100
		parea[is.na(parea)] <- calc_pa[is.na(parea)]
	}
	parea[parea < 0.1 | parea > 10000] <- NA_real_
	if (any(!is.na(parea))) d$plot_area <- parea

	sparea <- if (!is.null(r$area_harvested_bed_plot_m2)) as.numeric(r$area_harvested_bed_plot_m2) else rep(NA_real_, nrow(r))
	if (!is.null(r$length_of_rows_harvested) && !is.null(r$no_of_rows_harvested) && !is.null(r$space_btn_rows_harvested)) {
		calc_spa <- as.numeric(r$length_of_rows_harvested) * as.numeric(r$no_of_rows_harvested) * as.numeric(r$space_btn_rows_harvested) / 100
		sparea[is.na(sparea)] <- calc_spa[is.na(sparea)]
	}
	sparea[sparea <= 0 | sparea > 10000] <- NA_real_
	if (any(!is.na(sparea))) d$sampled_plot_area <- sparea


#chile, gm, sesbania, jhanttar, melon
 
	m <- matrix(byrow=TRUE, ncol=2, c(
		"amaranthus caudatus", "foxtail amaranth",
		"buck wheat", "buckwheat",
		"bw", NA,
		"brassica", NA, # perhaps add brassica to crops?
		"cruciferas", NA,
		"rough pro", NA, 
		"zallon", NA,
		"jumcean", NA,
		"intercroping", NA,
		"feet ollowed by mu", NA,	
		"feet followed by mu", NA,
		"no crop", "none",
		"beans, cow peas", "common bean;cowpea",
		"ajos", "garlic",
		"ajo", "garlic",
		"alfa alfa", "lucerne",
		"alfalfa", "lucerne",
		"gorsyhium hirsulu", "cotton",
		"g-hirtusum", "cotton",
		"cotoon", "cotton",		
		"algodon", "cotton",		
		"algodón", "cotton",
		"algodonero", "cotton",			  
		"algodaon", "cotton",
		"alubias", "common bean",
		"allium cepa", "onion",
		"amaranto", "amaranth",
		"amaranthus", "amaranth",
		"arvejas para congelado", "pea",
		"arveja", "pea",
		"gran pea", "pea",
		"vicia-aven", "oats;vetch", 
		"avena+vici", "oats;vetch", 
		"avena+vicia", "oats;vetch", 
		"avena + vicia", "oats;vetch", 
		"avena-vicia", "oats;vetch",
		"avena vicia", "oats;vetch", 
		"avena / vicia", "oats;vetch", 
		"avena", "oats",
		"avena sativa", "oats",
		"baira", "pearl millet",
		"bajra", "pearl millet",
		"bajwa", "pearl millet",
		"pearl millet", "pearl millet",
		"pearl-mill", "pearl millet",
		"beans&potatoes", "common bean;potato",
		"potato and rapeseed", "potato;rapeseed",
		"beet", "sugar beet",
		"berseem (fodder)", "berseem clover",
		"berseen", "berseem clover",
		"egyption", "berseem clover",
		"trifolium alexandrinum", "berseem clover",
		"blend", NA,
		"b napus", "rapeseed",		
		"b. napus", "rapeseed",		
		"nape seed", "rapeseed",		
		"brasica napus", "rapeseed",
		"rape-seed", "rapeseed",
		"cartamo", "safflower",
		"carthamus t.", "safflower",
		"canola", "rapeseed",
		"cebada", "barley",
		"hordeum vulgare", "barley",
		"cebolla", "onion",
		"ceral", "cereal",
		"cereals", "cereal",
		"cereal (magi)", "cereal",  #ragi?
		"cereal (mayil)", "cereal", #rice?
		"ceareals", "cereal",
		"cereales", "cereal",
		"cicer arietinum", "chickpea",
		"cicer  arietinum", "chickpea",
		"check pea", "chickpea",
		"checkpea", "chickpea",
		"chick pen", "chickpea",
		"chick pea", "chickpea",
		"chikpea", "chickpea",
		"chickpean", "chickpea",
		"chick-pea", "chickpea",
		"chile", "chili pepper",
		"chocho", "tarwi",		
		"clasterbean", "guar", 
		"clusterbean", "guar", 
		"clasverbeen", "guar", 
		"claslerbeen", "guar",  # cluster bean	
		"cyamopsis letraqonoloba", "guar", 
		"cyomipsis spps.", "guar", 
		"cyonopsis", "guar", 
		"coe pea", "cowpea", 
		"cow peas", "cowpea",
		"cojenus", "pigeon pea", 
		"cojanus", "pigeon pea", 
		"cojenus cojon", "pigeon pea", 
		"cajones", "pigeon pea",
		"pegion pea", "pigeon pea",		
		"compositea", NA, 
		"compositae", NA, 
		"corn", "maize",
		"maize cerial", "maize",
		"costan", "cotton",
		"sugar  beet-maize", "sugar beet; maize",	
		"cotton/vegetable", "cotton; vegetable",
		"cotlon", "cotton",
		"coton", "cotton",
		"cottan", "cotton",
		"cottoon", "cotton",
		"cowpeas", "cowpea",
		"cow pea", "cowpea",
		"crototeria (abono verde)", "crotalaria", 		
		"crototeria", "crotalaria",
		"dehneha", NA,
		"durum whea", "durum wheat",
		"t.aestivum", "wheat",
		"bread wheat", "wheat",
		"trigo hari", "wheat",
		"weed free fallow", "none",
		"fellow", "none",		
		"fallow", "none",
		"weedy fallow", "none",
		"fallowed", "none",
		"fababean", "faba bean",
		"faba been", "faba bean",
		"faba vulgaris", "faba bean",
		"fabaceae", "faba bean",
		"vicia faba", "faba bean",
		"legume: faba bean", "faba bean",
		"legume, faba bean", "faba bean",
		"vicia faba", "faba bean", 
		"faba vulgaris, vicia faba", "faba bean", 
		"fababeen", "faba bean", 
		"fabae bean", "faba bean", 
		"faba vulgaris", "faba bean", 
		"vicia laba", "faba bean",
		"vecia faba", "faba bean", 
		"habas", "faba bean",	
		"pisum sativm", "pea",
		"pistivum", "pea",
		"field peas", "pea",
		"peas barby blend", "pea",
		"field bean", "lablab",
		"field beans", "lablab",
		"pulses (faba bean and field pea)", "faba bean;pea", 
		"soja y poroto", "soybean;common bean",
		"fodder", "forage legume",
		"food legumes", "legume",
		"food legume", "legume",
		"leguminuos", "legume",
		"legums", "legume",
		"p. / legume", "legume",
		"frijol-mai", "common bean;maize",
		"legums.", "legume",
		"frijol", "common bean",
		"g. hirsutum", "cotton",
		"grasses", "forage legume",
		"green manuity", "green manure",
		"guisante", "pea",
		"maricot bean", "common bean",
		"haricot bean", "common bean",
		"chaincha", "common bean", #chaucha
		"beans", "common bean",
		"dry bean", "common bean",		
		"irish potato", "potato",
		"posoto", "potato",
		"lablab (legume)", "lablab",
		"lab.lab", "lablab",
		"lab-lab", "lablab",
		"lablab purpureus (cover crop)", "lablab",
		"lablab purpureus", "lablab",		
		"leaves vegetable followed by maize", "vegetable; maize",
		"lechuga", "lettuce",
		"legumes", "legume", 
		"legume", "legume",
		"leguminous", "legume",
		"leguminosa", "legume",
		"leguminosas", "legume",
		"leguminosae", "legume",
		"lentils", "lentil",
		"lino", "flax",
		"linseed", "flax",
		"lolium", "rye grass",
		"rye cover", "rye",
		"lupins", "white lupin",
		"lupinus albus", "white lupin",
		"lupinos albus", "white lupin",
		"lupino", "white lupin", #?
		"granpea", "grass pea",
		"grasspea", "grass pea",		
		"gramineae", "maize; rice",
		"areen manure", "green manure", 
		"green manude", "green manure", 
		"green maneme", "green manure", 
		"gree manure", "green manure", 
		"green manuring", "green manure", 
		"greem manure", "green manure", 
		"green manwe", "green manure", 
		"green manwere", "green manure",
		"green mamure", "green manure", 		
		"green mamude", "green manure", 
		"green monming", "green manure", 
		"grundnut", "groundnut",
		"groundnuts", "groundnut",
		"g'nut", "groundnut",		
		"ground nut", "groundnut",
		"ground nuts", "groundnut",
		"peanut (arachis)", "groundnut",				
		"main season", NA, 
		"maize", "maize", 
		"maiz/soja", "maize; soybean",
		"maiz", "maize",
		"maiz fodder", "maize",
		"maize (fodder)", "maize",
		"maíz", "maize",
		"zea mays l.", "maize",
		"zea mays", "maize",
		"maiz, bajo", "maize",
		"nung bean", "mung bean",
		"mung- pulses", "mung bean",
		"green gram", "mung bean",
		"green grame", "mung bean",
		"green grain", "mung bean",		
		"moung bean", "mung bean",
		"vigna radiata", "mung bean", 
		"vigra radiata", "mung bean", 
		"v. radiata moong", "mung bean", 	
		"vigra radiata", "mung bean", 		
		"maize,mung bean", "maize; mung bean",
		"maize-wheat", "maize; wheat",
		"maiz/papa", "maize;potato",
		"malinbean", NA,  # mung bean??
		"medcin plants", NA,
		"milicima aterrina", NA,
		"monsoon", "rice",
		"monsson rice", "rice",
		"munje wheat", "wheat",		
		"mung-pulses", "mung bean",
		"mung- pulse", "mung bean",
		"main baen", "mung bean", 
		"main bean", "mung bean", 
		"mung beans", "mung bean", 
		"mung baen", "mung bean", 
		"mung been", "mung bean", 
		"mung", "mung bean",
		"mustafara", NA,
		"mong bean", "mung bean",
		"moong bean", "mung bean",		
		"mong (v. radiata)", "mung bean",
		"mong", "mung bean",
		"moong", "mung bean",
		"moongbean", "mung bean",
		"munghean", "mung bean",
		"mungbeam", "mung bean",
		"mungbean", "mung bean",
		"mang bean", "mung bean",
		"mang beeb", "mung bean",
		"mangbean", "mung bean",
		"mann bean", "mung bean",
		"mandy seteria", "foxtail millet",
		"miaze", "maize",
		"o. sativa", 'rice',
		"oat", "oats", 
		"oilseed", "rapeseed", 
		"oliseed", "rapeseed", 
		"oil seed", "rapeseed",
		"oil crops", "rapeseed", 
		"oil crop", "rapeseed", 
		"palsan", "jute",
		"papa", "potato", 
		"papper crop", "pepper", 
		"patato", "potato",
		"potatoes", "potato",
		"potato and rape seed", "potato; rapeseed",
		"peas", "pea",
		"perco", NA,
		"pennisetum typhoides", "pearl millet",
		"pennisetum", "pearl millet",
		"peael millele", "pearl millet",
		"pearl mill", "pearl millet",
		"pearli miller", "pearl millet",
		"phacelia tanacetifolia", 'phacelia',
		"phaseolus vulgaris", "common bean",
		"phascows", "common bean", # maybe
		"pisum sativum", "pea",
		"pnlees", NA,
		"poroto", "common bean", 
		"pulsec", "pulse", 
		"pea for grain", "pea", 
		"pulses", "pulse", 
		"pulse", "pulse", 
		"pulse crop", "pulse", 		
		"purperureus", "lablab",
		"quinua", "quinoa", 
		"rape", "rapeseed",
		"rape seed", "rapeseed",
		"rape seat", "rapeseed",
		"raphanus spp", "radish",
		"raphanus spp.", "radish", 
		"rapha nus spp", "radish",
		"raphanus satirus l", "radish",
		"raphanus sativus l.", "radish",
		"aman rice", "rice",
		"aman rcie", "rice",		
		"cereal (rice)", "rice",
		"cereal  (rice)", "rice",		
		"upland ric", "rice",
		"lowland rice", "rice",
		"ric", "rice",
		"rice (cereals)", "rice",
		"rice-cereal", "rice",
		"rice, cereal", "rice",
		"rice seed production", 'rice',
		"rice/paddy", "rice",
		"rice/graimineae", "rice",
		"rice wheat", "rice;wheat",		
		"monsoon rice", "rice",
		"rice (cereal)", "rice",
		"cereal rice", "rice",
		"oryza sativa l.", "rice", 
		"oryza sativa", "rice",
		"o sativa", "rice",
		"paddy legume", "rice",
		"paddy", "rice",
		"paddy (rice)", "rice",
		"paady", "rice",
		#"root", "root crop", 
		"saf flower", "safflower",
		"seaome", "sesame",		
		"dhaincha", "sesbania",
		"dantcha", "sesbania",
		"dencha", "sesbania",
		"dhencha", "sesbania",
		"gm, sesbania", "sesbania",
		"jhanttar", "sesbania",		
		"cesbania", "sesbania",
		"sesbania i", "sesbania",
		"sesbania indica", "sesbania",
		"sesbania sp.", "sesbania",
		"sesbaniasp", "sesbania",
		"sesbania\\", "sesbania",
		"sesbania aculeata", "sesbania",
		"sesbania as gm", "sesbania",
		"gm by sesbania", "sesbania",
		"serbania", "sesbania",
		"seed production", NA,
		"sinapis", "mustard",
		"siga", NA,
		"sogo", "sorghum",
		"sorgo", "sorghum", 
		"sorgo forr", "sorghum", 
		"sorgo forrage", "sorghum", 
		"sorgo forrajero", "sorghum", 		
		"forage sorghum", "sorghum", 
		"lagume crop(soyabean)", "soybean",
		"soja bean", "soybean",
		"glycin max", "soybean",
		"giycin max", "soybean",
		"sayabean", "soybean", 
		"soja beans", "soybean", 
		"soybean js-335", "soybean", 
		"soybean-js 335", "soybean", 
		"soy bean", "soybean", 
		"soybeans", "soybean", 
		"soybean", "soybean",
		"soyabean", "soybean",
		"soyabeen", "soybean",
		"soyabeam", "soybean",
		"soybea", "soybean",
		"soybaean", "soybean", 
		"soya beans", "soybean", 
		"soya bean", "soybean",
		"soyasean", "soybean",
		"soy bean", "soybean",
		"soybean (glycine max)", "soybean",
		"soy been", "soybean",
		"soya- oilseed", "soybean;oilseed",
		"soyabeans", "soybean",
		"sugar cane", "sugarcane",
		"sugar came", "sugarcane",
		"sugar beet-maize", "sugar beet; maize",
		"suger beet", "sugar beet",
		"sugar beet", "sugar beet",
		"sugerbeet", "sugar beet",
		"sugarr beets", "sugar beet",
		"sugar beat", "sugar beet",
		"sugor beet", "sugar beet",
		"sugorbeet", "sugar beet",
		"sugar beattrefoil", "sugar beet",			
		"sija", "soybean",
		"soja", "soybean",
		"soja ciclo corto", "soybean",
		"soya", "soybean",
		"soyben", "soybean",
		"soya-oil seed", "soybean",
		"soya- oil seed", "soybean",
		"sunflover", "sunflower",
		"sunflower (helianthus annuus l)", "sunflower",
		"sunflower; compositae", "sunflower",
		"helianthus annuus", "sunflower",
		"helianthus annus", "sunflower",
		"girasol", "sunflower",
		"sun flower", "sunflower",		
		"sunhanp", "sunn hemp",
		"samhamp", "sunn hemp",
		"sannhemp", "sunn hemp",
		"sanphemp", "sunn hemp",
		"sandaemp", "sunn hemp",
		"sunnhamp", "sunn hemp",
		"sunhemo", "sunn hemp",
		"srunhemp", "sunn hemp",
		"sunhavop", "sunn hemp",
		"sunhemp (flax)", "sunn hemp",
		"sunhimp (flax)", "sunn hemp",
		"sun-hamp", "sunn hemp", 
		"sunhamp", "sunn hemp",
		"sunhamn", "sunn hemp", 
		"sun-hamp", "sunn hemp", 
		"sanhamp", "sunn hemp", 
		"sun hemp", "sunn hemp", 
		"sunnhemp", "sunn hemp", 
		"sunhimp", "sunn hemp", 
		"sunhamp", "sunn hemp",
		"sunhemp", "sunn hemp",
		"sunheop", "sunn hemp",
		"sumhemp", "sunn hemp",
		"sunhead", "sunn hemp",
		"sun heuf", "sunn hemp",
		"sunyhemp", "sunn hemp",
		"synhemp", "sunn hemp",
		"synheme", "sunn hemp",
		"symhemp", "sunn hemp",
		"super beat", "sugar beet",
		"sweet potatos", "sweetpotato",
		"sweet potatoes", "sweetpotato",
		"tramanrice", "rice",
		"trebol blanco", "white clover", 
		"trebol rojo", "red clover",
		"trifolium platense", "red clover", 		
		"trefoil", "clover",		
		"trefoil clover", "clover",		
		"trebol-soja", "clover; soybean",
		"trigo", "wheat", 
		"trigo harinero", "wheat",
		"trifolium alexandrium", "berseem clover", 
		"trifolium alexandium", "berseem clover", 
		"trifolium repens", "white clover", 
		"trifolim repens", "white clover", 
		"trifolium rpn", "white clover", 
		"trifolium ppn", "white clover", 
		"trypholium subterraneum", "subterranean clover",
		"triticale", "triticale",
		"triticum", "wheat",
		"t. aestivum", "wheat",
		"upland rice", "rice",
		"pulse (v. mungo)", "black gram", 		
		"urdbean (black gram)", "black gram",
		"urdbean", "black gram",
		"urdbean- pulses", "black gram",
		"urdbean-pulses", "black gram",
		"black-gram", "black gram",	
		"mash", "black gram",
		"ves", "vetch",
		"beza", "vetch",
		"veza", "vetch",
		"vegetable", "vegetable",
		"vegetabls", "vegetable",
		"vegateables", "vegetable",
		"water melon", "watermelon",
		"spring wheat", "wheat",			
		"weeds", "none",
		"cereal", "cereal", 		
		"beans", "common bean",
		"bean", "common bean",
		"onions", "onion",
		"vegetables", "vegetable",
		"mayz-nabo-trigo", "maize;turnip;wheat",
		"crop", NA)
	)

	if (is.null(r$use_of_field_specify_crop)) {
		d$previous_crop <- as.character(NA)	
	} else {
		prcrop <- trimws(gsub("\\s+", " ", tolower(r$use_of_field_specify_crop)))
		h <- cbind(1:nrow(r), match(prcrop, m[,1])) |> na.omit()
		prcrop[h[,1]] <- m[h[,2], 2]
		d$previous_crop <- prcrop
	}
	if (!is.null(r$use_of_field_in_year_preceding_trial_sowing)) {
		fallow <- is.na(d$previous_crop) & grepl("fallow", r$use_of_field_in_year_preceding_trial_sowing, ignore.case=TRUE)
		d$previous_crop[fallow] <- "none"
	}
	if (is.null(r$`1000_grain_weight`)) {
		d$seed_weight <- as.numeric(NA)	
	} else {
		d$seed_weight <- as.numeric(r$`1000_grain_weight`)
	}
	
	# Extract NPK fertilizer rates: multiply product rate (fertilizer_kg/ha_k) by grade (%) when kg/ha is given
	# and % is a valid product grade (or 100%); when kg/ha is absent, cooperators entered nutrient kg/ha directly.
	fertfun <- function(x, pat, max_grade, oxide_div=1) {
		cols <- grep(pat, colnames(x), value=TRUE, ignore.case=TRUE)
		n <- nrow(x)
		if (length(cols) == 0) return(cbind(rep(NA_real_, n), rep(NA_real_, n)))
		tot <- rep(0, n)
		has_any <- rep(FALSE, n)
		splits <- rep(0L, n)
		for (cl in cols) {
			idx <- sub(".*_([0-9]+)$", "\\1", cl)
			kg_col <- paste0("fertilizer_kg/ha_", idx)
			pct <- as.numeric(x[[cl]])
			kg <- if (kg_col %in% colnames(x)) as.numeric(x[[kg_col]]) else rep(NA_real_, n)
			kg[!is.na(kg) & kg <= 0] <- NA_real_
			ok <- !is.na(pct) & pct >= 0
			has_any <- has_any | ok
			# Product rate * grade/100 when product kg/ha is reported and grade is physically plausible (or 100%)
			use_grade <- ok & !is.na(kg) & (pct <= max_grade | pct == 100)
			amt <- rep(0, n)
			amt[use_grade] <- kg[use_grade] * pct[use_grade] / 100
			amt[ok & !use_grade] <- pct[ok & !use_grade]
			if (grepl("p2o5|k2o", cl, ignore.case=TRUE)) amt <- amt / oxide_div
			tot <- tot + amt
			splits <- splits + as.integer(amt > 0)
		}
		tot[!has_any] <- NA_real_
		splits[!has_any] <- NA_integer_
		cbind(tot, splits)
	}

	nf <- fertfun(r, "^fertilizer_%n_[0-9]+$", max_grade=46, oxide_div=1)
	d$N_fertilizer <- nf[, 1]
	d$N_splits <- as.integer(nf[, 2])
	d$P_fertilizer <- fertfun(r, "^fertilizer_%p(2o5)?_[0-9]+$", max_grade=55, oxide_div=2.29)[, 1]
	d$K_fertilizer <- fertfun(r, "^fertilizer_%k(2o)?_[0-9]+$", max_grade=65, oxide_div=1.2051)[, 1]

	if (!is.null(r$fertilizer_applied)) {
		fa <- tolower(trimws(as.character(r$fertilizer_applied)))
		d$fertilizer_used <- ifelse(fa == "yes", TRUE, ifelse(fa == "no", FALSE, NA))
		no_f <- !is.na(d$fertilizer_used) & !d$fertilizer_used
		d$N_fertilizer[no_f & is.na(d$N_fertilizer)] <- 0
		d$P_fertilizer[no_f & is.na(d$P_fertilizer)] <- 0
		d$K_fertilizer[no_f & is.na(d$K_fertilizer)] <- 0
		d$N_splits[no_f & is.na(d$N_splits)] <- 0L
	}
	fdate_cols <- grep("^fertilizer_[0-9]+$", colnames(r), value=TRUE)
	if (length(fdate_cols) > 0) {
		fdate_cols <- fdate_cols[order(as.integer(sub("^fertilizer_", "", fdate_cols)))]
		fmat <- sapply(fdate_cols, function(cl) as.character(as.Date(r[[cl]], "%b %d %Y")))
		if (!is.matrix(fmat)) fmat <- matrix(fmat, ncol=1)
		fdates <- apply(fmat, 1, function(z) {
			z <- z[!is.na(z) & nzchar(z)]
			if (length(z) == 0) NA_character_ else paste(z, collapse=";")
		})
		if (any(!is.na(fdates))) d$fertilizer_date <- fdates
	}

	if (!is.null(r$soil_percent_organic_matter)) {
		d$soil_SOC <- as.numeric(r$soil_percent_organic_matter) * 0.58
		d$soil_SOC[d$soil_SOC == 0] <- NA
	}
	if (!is.null(r$soil_ph_actual_value)) {
		d$soil_pH <- as.numeric(r$soil_ph_actual_value)
		d$soil_pH[d$soil_pH == 0] <- NA
	}
	stex <- if (!is.null(r$soil_surface_texture)) tolower(trimws(as.character(r$soil_surface_texture))) else rep(NA_character_, nrow(r))
	if (!is.null(r$soil_other_surface_texture)) {
		s2 <- tolower(trimws(as.character(r$soil_other_surface_texture)))
		stex[is.na(stex) | stex %in% c("", "other", "unknown")] <- s2[is.na(stex) | stex %in% c("", "other", "unknown")]
	}
	stex_map <- c(
		"clay" = "clay", "clay loam" = "clay loam", "loam" = "loam", "loamy sand" = "loamy sand",
		"sand" = "sand", "sandy" = "sand", "sandy clay" = "sandy clay", "sandy clay loam" = "sandy clay loam",
		"sandy loam" = "sandy loam", "silt" = "silt", "silt loam" = "silty loam", "silty loam" = "silty loam",
		"silty clay" = "silty clay", "silty clay loam" = "silty clay loam",
		"fine" = "fine", "medium" = "medium", "coarse" = "coarse", "unknown" = "unknown"
	)
	stex <- unname(stex_map[stex])
	if (any(!is.na(stex))) d$soil_texture <- stex
	if (!is.null(r$soil_depth_of_root_zone)) {
		sdep <- as.numeric(r$soil_depth_of_root_zone)
		sdep[sdep <= 0 | sdep > 200] <- NA_real_
		if (any(!is.na(sdep))) d$soil_depth <- sdep
	}

	d$country[d$country== "Dem Rep of Congo"] <- "Democratic Republic of the Congo"
	d$country[d$country== "U A Emirates"] <- "United Arab Emirates"
	d$country[d$country== "Swaziland"] <- "Eswatini"
	d$country[d$country == "Bosnia"] <- "Bosnia and Herzegovina"
	d$country[d$country == "Viet Nam"] <- "Vietnam"


	# more could be done. But we should not keep ALL CAPS
	d$location <- carobiner::fix_name(d$location, "title")
	d$location <- gsub(" Ltd$", " LTD", d$location)

	d$geo_from_source <- TRUE
	d$geo_from_source[is.na(d$latitude)|is.na(d$longitude)] <- NA
	d <- fill_missing_geo(d)
	
	i <- which(d$location %in% c("Aurangabad, Gangapur, Ajeet Seeds LTD", "Gangapur Ryd Center"))
	d$longitude[i] <- 75.0822
	d$latitude[i] <- 19.6927
	d$geo_from_source[i] <- FALSE
	
	i <- which(d$location == "Black Sea  A.R.I.")
	d$longitude[i] <- 36.4889
	d$latitude[i] <- 41.2335
	d$geo_from_source[i] <- FALSE

	i <- which(d$location == "Sanliurfa-Akcakale,  A.R.I")
	d$latitude[i] <- 36.72
	d$geo_from_source[i] <- FALSE

	i <- d$location == "Bagh-E-Zakherah Taloqan, Aria"
	d$longitude[i] <- 69.48988
	d$geo_from_source[i] <- FALSE

	i <- d$location == "Bardc, Quetta"
	d$latitude[i] <- 30.193
	d$geo_from_source[i] <- FALSE

	i <- which(d$location == "Exp.Farm Kasapa, U.Lubumbashi")
	d$location[i] <- "Exp. Farm Kasapa, University of Lubumbashi"
	d$longitude[i] <- 27.4144
	d$latitude[i] <- -11.5657
	d$geo_from_source[i] <- FALSE

	i <- which(d$location == "Lyamungo")
	d$longitude[i] <- 37.249
	d$latitude[i] <- -3.248
	d$geo_from_source[i] <- FALSE

	i <- grep("Karaj", d$location)
	d$latitude[i] <- 35.802
	d$geo_from_source[i] <- FALSE

	# Sign error: Spain "Juan Luis" has +6.2833 E (Mediterranean Sea) instead of -6.2833 W (Cadiz)
	i <- which(d$country == "Spain" & d$location == "Juan Luis" & d$longitude > 0)
	d$longitude[i] <- -d$longitude[i]
	d$geo_from_source[i] <- FALSE

	# Disambiguate generic Loc_desc names that belong to distinct CIMMYT Loc_no stations
	i <- which(d$country == "Lesotho" & d$location == "Agricultural Research Station" & !is.na(d$longitude))
	d$location[i[d$longitude[i] < 28]] <- "Maseru, Agricultural Research Station"        # Loc_no 10301 (27.50E, -29.30S, 1510 m)
	d$location[i[d$longitude[i] >= 28]] <- "Thaba-Tseka, Agricultural Research Station"  # Loc_no 10302 (28.60E, -29.52S, 2250 m)

	i <- which(d$country == "Paraguay" & d$location == "Cria" & !is.na(d$longitude))
	d$location[i[d$longitude[i] > -56.5]] <- "Capitan Miranda, Cria"                     # Loc_no 51402 (-55.82W, -27.28S, 200 m; Itapua)
	d$location[i[d$longitude[i] <= -56.5]] <- "Central, Cria"                            # Loc_no 51410 (-57.32W, -25.43S, 127 m; Central Dept)

	i <- which(d$country == "Switzerland" & d$location == "Swiss Fed. Res. Stn. For Agronomy" & !is.na(d$longitude))
	d$location[i[d$longitude[i] < 7.5]] <- "Lausanne, Swiss Fed. Res. Stn. For Agronomy"           # Loc_no 63801 (6.67E, 46.53N, 430 m; Agroscope Pully/Lausanne)
	d$location[i[d$longitude[i] >= 7.5]] <- "Zurich-Reckenholz, Swiss Fed. Res. Stn. For Agronomy" # Loc_no 63802 (8.53E, 47.48N, 445 m; Agroscope Reckenholz)

	i <- which(d$country == "Turkey" & d$location == "Faculty of Agriculture" & !is.na(d$longitude))
	d$location[i[d$longitude[i] < 35]] <- "Tekirdag, Faculty of Agriculture"             # Loc_no 21221 (27.50E, 40.97N, 0 m; Trakya / Namik Kemal Univ.)
	d$location[i[d$longitude[i] >= 35]] <- "Diyarbakir, Faculty of Agriculture"          # Loc_no 21222 (40.22E, 37.90N, 664 m; Dicle Univ. / GAP)

	# Resolve inconsistent coordinates across Loc_no where one coordinate is clearly superior
	# (done prior to whole-degree fixes; pairs representing genuinely distinct stations are left as-is)
	i <- which(d$country == "Ethiopia" & d$location == "Adet" & d$longitude > 37.6)
	d$longitude[i] <- 37 + 28/60 # Adet ARC (11.27N, 37.47E); Loc_no 12219 (37.82E, 11.45N) is ~43 km NE
	d$latitude[i] <- 11 + 16/60
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Ethiopia" & d$location == "Debre Zeit" & d$latitude > 8.85)
	d$longitude[i] <- 39.0 # Debre Zeit ARC, Bishoftu (8.75N, 38.99E); Loc_no 12206 (8.92N) is ~17 km N
	d$latitude[i] <- 8 + 46/60
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Ethiopia" & d$location == "Melkassa" & d$longitude < 39.25)
	d$longitude[i] <- 39 + 20/60 # Melkassa ARC (8.40N, 39.35E); Loc_no 12220 (39.20E) is ~15 km W
	d$latitude[i] <- 8 + 23/60
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Mexico" & d$location == "Ciano" & d$latitude < 27.36)
	d$longitude[i] <- -(109 + 56/60) # CENEB/CIANO Norman Borlaug (27.37N, -109.93W)
	d$latitude[i] <- 27 + 23/60
	d$geo_from_source[i] <- FALSE

	# Fix rough whole-degree (0' or invalid 60') coordinates from Loc_data
	# Columns: country, location, latitude, longitude, geo_uncertainty (m, or NA)
	gfix <- matrix(byrow=TRUE, ncol=5, c(
		# Both lat and lon whole in source
		"Egypt", "Giza Res. Inst.", 30.0247, 31.1922, NA, # Giza ARC (source 31N 30E had lat/lon swapped)
		"Egypt", "Qualubiya, Fcri", 30.1333, 31.2667, NA, # Bahtim FCRI/ARC (matches Bahtim, Fcri; source 30N 27E is 400 km W in desert)
		"Turkey", "Ankara Universty Haymana", 39.43111, 32.49556, 10000, # https://en.wikipedia.org/wiki/Haymana (source 39d60'N 32d60'E)
		"Iran", "Kelardasht Cereal Res.", 36.4833, 51.1, NA, # google (matches Kelardasht, Spii)
		"Zambia", "Malashi-Mpika", -11.78333, 31.45, NA, # from other records in this group (source 9S 31E is ~300 km N)
		"Norway", "Staur Exp. Stn.", 60.71804, 11.19414, 7000, # https://en.wikipedia.org/wiki/Stangebyen; Staur farm ~7 km W (https://snl.no/Staur)
		"Libya", "Kufra Production Project", 24.183, 23.283, NA, # Kufra center-pivot project (source 25N 23E is ~94 km N)
		"Cameroon", "Ira-Bambui/upper Farm", 6.066, 10.266, NA, # IRAD Bambui Upper Farm (alt ~2000 m)
		"India", "Rrs, Faridkot", 30.6763, 74.7504, NA, # PAU RRS Faridkot (source 30d60'N 74d60'E)
		"Spain", "Cida \"\"las Torres\"\"", 37.5167, -5.9667, NA, # IFAPA Centro Las Torres, Alcala del Rio (matches Cida-Las Torres; alt 8 m)
		"Spain", "Cida Las Torres", 37.5167, -5.9667, NA, # IFAPA Centro Las Torres, Alcala del Rio (alt 8 m)
		# Single axis whole in source and clearly off (>= ~17 km or invalid 60')
		"Iran", "Gachsaran -Agric. Res. Stn, Dari", 30.3333, 50.8333, NA, # DARI Gachsaran is 30d20'N 50d50'E (source 50E is ~80 km W)
		"Iran", "Gachsaran", 30.3333, 50.8333, NA, # DARI Gachsaran is 30d20'N 50d50'E (source 50E is ~80 km W)
		"Argentina", "Criadero Buck", -38.3333, -59.6667, NA, # matches Jose Buck in this group (source 59W missing 40' W, ~58 km E)
		"Italy", "S. Michele", 39.397, 9.088, NA, # AGRIS Sardegna Azienda San Michele, Ussana (source 39d10'N 9E is in sea/Cagliari)
		"India", "Rars Shillangami Nagaon", 26.3547, 92.6303, NA, # AAU RARS Shillongani, Nagaon, Assam (source 26N 90d45'E is ~190 km W)
		"Nigeria", "Kadawa", 11.65, 8.43, NA, # IAR/ABU Kadawa Irrigation Res. Stn., Kano (source 12N 8d36'E is ~43 km N)
		"Thailand", "Maejo University", 18.8953, 99.0136, NA, # Maejo University, Chiang Mai (source 18d39'N 99E is ~28 km S)
		"China", "Cheng De Inst. of Agric. Sci.", 40.954, 117.963, NA, # Chengde, Hebei (source 41d57'N has 1-deg lat typo, ~113 km N)
		"Canada", "Univ. of Guelph", 43.533, -80.226, NA, # University of Guelph, Ontario (source 43N 80d25'W is ~60 km S)
		"China", "Zhang Bei", 41.150, 114.700, NA, # Zhangbei County, Hebei, alt ~1400 m (source 41d8'N 113E is ~142 km W)
		"Italy", "Ottava (sassari)", 40.733, 8.517, NA, # Univ. di Sassari experimental farm, Ottava, alt 80 m (source 9E is ~43 km E)
		"Nepal", "Nepal Arc Hill Crops", 27.6391, 86.1409, NA, # NARC HCRP Kabre, Dolakha, alt 1750 m (source 86d60'E is ~85 km E)
		"Brazil", "Est. Exp. Rio Paranaiba-Saogotardo", -19.31, -46.05, NA, # Sao Gotardo / Rio Paranaiba, MG (alt ~1100 m)
		"Germany", "Saatzuchtstation Langenstein", 51.85, 10.99, NA, # Langenstein, Halberstadt (source 51d42'N is ~17 km S)
		"Egypt", "El-Kasr", 31.367, 27.150, NA, # Al-Qasr, Marsa Matrouh, FCRI/ARC (source 31d14'N 27E is ~25 km SW)
		"Tanzania", "Hai", -3.2333, 37.21, NA, # SARI Hai/Lyamungo area (source 37E is ~23 km W)
		"France", "Ferme De Loudes", 43.325, 2.000, NA # Limagrain Ferme de Loudes, Castelnaudary (source 43d30'N is ~19 km N)

		# Borderline cases needing verification before enabling:
		# ,"Bangladesh", "Wheat Testing Station", 25.6333, 88.6500, NA # BARI/BWMRI alt 28 m (source 25N 89E); likely WRC Nashipur/Dinajpur (matches Dinajpur, Wrc, Bari) or Rangpur/Bogra
		# ,"France", "Verneuil L'etang", 48.644, 2.838, NA # Verneuil-l'Etang near Paris; source 43d20'N 2E alt 165 m matches Limagrain Castelnaudary - verify actual trial site
		# ,"Algeria", "Zakaria", 35.40, 1.57, NA # ITGC alt 980 m; source 34d36'N 1E is in desert ~100 km SW of ITGC Tiaret - verify
		# ,"Egypt", "Tag El-Ezz", 30.95, 31.53, NA # ARC Tag El-Ezz, Temay El-Amdid, Dakahlia (source 31d1'N 31E is ~50 km W) - verify exact station pin
	))

	is_whole <- !is.na(d$latitude) & !is.na(d$longitude) &
		(d$latitude %% 1 == 0 | d$longitude %% 1 == 0)
	for (k in seq_len(nrow(gfix))) {
		i <- which(is_whole & d$country == gfix[k, 1] & d$location == gfix[k, 2])
		if (length(i) > 0) {
			d$latitude[i] <- as.numeric(gfix[k, 3])
			d$longitude[i] <- as.numeric(gfix[k, 4])
			d$geo_from_source[i] <- FALSE
			if (!is.na(gfix[k, 5])) {
				if (is.null(d$geo_uncertainty)) d$geo_uncertainty <- as.numeric(NA)
				d$geo_uncertainty[i] <- as.numeric(gfix[k, 5])
			}
		}
	}

	# Other stations with whole-degree coordinates in Loc_data whose exact farm pin could not be verified:
	# Criadero Thomas (Argentina, -36, -60), Pannar (South Africa, -26.33, 29), Unsan (North Korea, 39.38, 126),
	# Plant Immunology Lab. (Kazakhstan, 43.5, 75),
	# Nadirogullari Farm (Turkey, 38.13, 41), Junhu (China, 43d60'N 87d1'E), Oldafo (Zimbabwe, -19.75, 30).
	# Note: ~31 other single-whole-degree stations (e.g. Kulumsa, Pantnagar, Zamorano, Chokwe, Miramar, Volcani)
	# genuinely lie within ~1-14 km of a whole-degree meridian/parallel, so blanket 111 km uncertainty is not applied.

	gnew <- data.frame(
		country = c("Egypt", "Egypt", "Bangladesh", "India", "Egypt", "Italy", "Nepal", "Sudan", "Zambia", "Iraq", "Bangladesh",
			"Indonesia", "Kenya", "Thailand", "Iran", "Iran", "France", "Iran", "India"),
		location = c("Nobaria", "Gemmeiza A.R.S.", "Rajshahi A.R.S.", "Anguthi Kaveri Seed", "Sakha", "Argelato", "Khumaltar A.R.I.", "Hudeiba", "Mt Makulu Research Sta", "Al-Tuwaitha", "Ishurdi Reg. A.R.S.", "Sulawesi-Malino", "Npbrc-Njoro", "Phrae", "Darab Agric. Res. Stn.",
			"Parsabad, Moghan Ars -Spii", "Allonnes", "Zabol, Zahak Stn., Spii", "Karnal, Rice Farm, Syngenta"),
		lon = c(30.23, 31.1256, 88.6011, 77.88, 30.9472, 11.3436, 85.3289, 33.9333, 28.2717, 44.5119, 89.0628, 119.8567, 35.9444, 100.1411, 54.5406,
			47.9175, 1.6561, 61.6803, 76.9844),
		lat = c(30.69, 30.7892, 24.3739, 27.17, 31.0889, 44.6401, 27.6547, 17.55, -15.5706, 33.1994, 24.1306, -5.2475, -0.33, 18.1458, 28.7517,
			39.6483, 48.3306, 30.8939, 29.6919)
	)
	for (k in seq_len(nrow(gnew))) {
		i <- which(d$country == gnew$country[k] & d$location == gnew$location[k])
		if (length(i) > 0) {
			d$longitude[i] <- gnew$lon[k]
			d$latitude[i] <- gnew$lat[k]
			d$geo_from_source[i] <- FALSE
		}
	}
  
	tolow <- function(x) if (is.null(x)) NULL else tolower(x)

	d$plant_height <- r$plant_height
	d$sterility_index <- r$sterility_index
	d$bird_damage <- tolow(r$bird_damage)
	d$hail_damage <- tolow(r$hail_damage)
	if (!is.null(r$insect_damage)) d$pest_severity <- tolow(r$insect_damage)
	if (!is.null(r$weed_problem)) d$weed_severity <- tolow(r$weed_problem)
	d$soil_type <- tolow(r$soil_clasification)
	if (!is.null(r$soil_aluminium_toxicity)) d$soil_aluminium_toxicity <- tolower(r$soil_aluminium_toxicity) == "yes"

	if (!is.null(r$feconcentration)) {
		d$grain_Fe <- r$feconcentration / 1000
		d$grain_Fe[d$grain_Fe == 0] <- NA
	}
	if (!is.null(r$znconcentration)) {
		d$grain_Zn <- r$znconcentration / 1000
		d$grain_Zn[d$grain_Zn == 0] <- NA
	}
	if (!is.null(r$major_weed_species)) d$weed_species <- wheat_weeds(r$major_weed_species)

	if (!is.null(r$fungicide)) d$fungicide_used <- tolower(r$fungicide) == "yes"
	if (!is.null(r$pesticide)) d$insecticide_used <- tolower(r$pesticide) == "yes"
	if (!is.null(r$herbicide)) d$herbicide_used <- tolower(r$herbicide) == "yes"
	if (!is.null(r$major_weed_species)) d <- weed_remarks(d, r$major_weed_species)
	d$herbicide_damage <- tolow(r$herbicide_damage)
	
	clean_product <- function(x) {
		if (!is.null(x)) {
			x <- gsub(" and | \\+ |, | - | y | amd ", ";", tolower(x))
			x <- gsub("  ", " ", x)
		}
		x
	}
	
	#d$herbicide_product <- clean_product(r$`herbicide_product(s)`)	
	#d$fungicide_product <- clean_product(r$`fungicide_product(s)`)
	#d$insecticide_product <- clean_product(r$`insecticide_product(s)`)
	
	if (!is.null(r$grain_moisture)) {
		gm <- as.numeric(r$grain_moisture)
		gm[gm < 0 | gm > 90] <- NA_real_
	} else {
		gm <- rep(NA_real_, nrow(d))
	}
	d$yield_moisture <- gm
	if (all(is.na(gm))) {
		d$yield_isfresh <- NA
	}

	d$record_id <- r$record_id <- 1:nrow(d)
	coalesce_col <- function(df, cols) {
		out <- rep(NA_real_, nrow(df))
		for (cl in cols) {
			if (!is.null(df[[cl]])) {
				v <- as.numeric(df[[cl]])
				out[is.na(out)] <- v[is.na(out)]
			}
		}
		if (any(!is.na(out))) out else NULL
	}
	x <- d["record_id"]
	x$blast_severity <- coalesce_col(r, c("blast_severity", "blast severity"))
	x$blast_intensity <- coalesce_col(r, c("blast_intensity", "blast intensity"))
	x$wheat_blast <- coalesce_col(r, c("wheat blast (pyricularia)"))
	x$powdery_mildew <- r$powdery_mildew
	x$stem_rust <- r$stem_rust
	x$leaf_rust <- r$leaf_rust
	x$fusarium_scab_spike <- r$fusarium_scab_spike
	x$fusarium_graminearum <- coalesce_col(r, c("fusarium_graminearum", "fusarium graminearum severity"))
	x$fusarium_spp <- r$fusarium_spp
	x$fusarium <- r$fusarium_nivale_on_leaf
	x$helminthosporium_sativum_leaf <- r$helminthosporium_sativum_leaf
	x$leaf_spot <- r$helminthosporium_species
	x$septoria_tritici_blotch <- r$septoria_tritici_blotch
	x$septoria_spp <- r$septoria_species
	x$stripe_rust_on_leaf <- r$stripe_rust_on_leaf
	x$yellow_rust <- r$stripe_rust_in_spike
	x$pyrenophora_tritici_repentis <- r$h_tritici_repentis

	if (ncol(x) > 1) {
		nms <- names(x)[-1]
		x <- reshape(x, varying=nms, times=nms, direction="long", v.names="disease_severity")
		x <- x[!is.na(x$disease_severity), ]
		x$id <- NULL
		rownames(x) <- NULL
		colnames(x)[2] <- "disease"
		x$disease <- gsub("_", " ", x$disease)
		x$disease_severity <- as.character(x$disease_severity)
		if (nrow(x) == 0) x <- NULL
	} else {
		x <- NULL
	}
	
	list(wide=unique(d), long=if (is.null(x)) NULL else unique(x))
}


fill_missing_geo <- function(d) {
	miss <- is.na(d$longitude) | is.na(d$latitude)
	if (!any(miss)) return(d)

	# Coordinates from other varieties_wheat datasets for stations missing lon/lat in some Loc_data files
	# Columns: country, location, longitude, latitude
	gmiss <- matrix(byrow=TRUE, ncol=4, c(
		"Afghanistan", "Shesham Bagh", 70.45, 34.41667,
		"Argentina", "Criadero Cereales Aca", -61.96667, -38.58333,
		"Argentina", "El Recuerdo", -61.15, -33.73333,
		"Argentina", "Marcos Juarez, Eea, Inta", -62.11667, -32.7,
		"Azerbaijan", "Res. Inst.", 48.08333, 40.08333,
		"Bangladesh", "Jamalpur", 89.91667, 24.93333,
		"Brazil", "C. Exp. Pesquisa Fundacep Feco", -53.6, -28.63333,
		"Brazil", "Cnp-Soja", -51.18333, -23.2,
		"Brazil", "E.E. Tatui", -47.85, -23.36667,
		"Brazil", "Londrina", -51.16667, -23.36667,
		"Brazil", "Ocepar-Palotina", -53.83333, -24.28333,
		"China", "Hubei Academy of Agricultural Sciences", 114.33333, 31.08333,
		"China", "Laomancheng", 87.58333, 43.76667,
		"China", "Xindu County Dafong Sit", 103.81667, 30.93333,
		"China", "Xinjiang Academy of Agricultural", 86.03333, 44.31667,
		"France", "Lochow Petkus", 1.13333, 48.83333,
		"Georgia", "Tserovani", 44.65, 41.86667,
		"India", "Karnal, Iiwbr", 77.03333, 29.66667,
		"India", "Ugar Sugar Factory Res. Farm", 75.11667, 15.43333,
		"Iran", "Moghan Cereal Res.", 48.3, 38.25,
		"Mexico", "Ciano Stn.", -109.93333, 27.35,
		"North Korea", "Unsan Exp. Stn, Ifc", 126, 39.38333,
		"Romania", "Iccpt-Fundulea", 26.53333, 44.4,
		"Spain", "Gimenells", 0.53333, 41.58333,
		"Switzerland", "Chang Ins", 6.23333, 46.4,
		"Turkey", "Diyarbakir, Southe.Anatolian -A.R.I.", 40.2, 37.91667,
		"Turkey", "Harran Univ., Fac. of Agric.", 38.93333, 36.7,
		"United States", "Oklahoma State Univ.", -97.06667, 36.1,
		"Uruguay", "Erro", -58.08333, -33.71667
	))

	for (k in seq_len(nrow(gmiss))) {
		i <- which(miss & d$country == gmiss[k, 1] & d$location == gmiss[k, 2])
		if (length(i) > 0) {
			d$longitude[i] <- as.numeric(gmiss[k, 3])
			d$latitude[i] <- as.numeric(gmiss[k, 4])
			d$geo_from_source[i] <- FALSE
		}
	}
	d
}


# Location means from the summary workbook (such as "42ND ESWYT.xls"), for datasets of which the RawData file has the
# data of another nursery. The workbook has a sheet for each trait, with the entries in rows and the trials in columns.
# Returns a table like RawData, with one value for each trait, trial and entry
# For four nurseries with a correct RawData file, these values are the means of the replicates, except that they are
# - yield: the same as in the GrnYld file. In many trials with two replicates these are adjusted means
# - rust: the highest value of the replicates
# - scores: rounded or the highest value
# loc: table like Loc_data
read_wheat_means <- function(f, cycle, loc) {

	# Rust is severity and reaction, such as "40MS" and "TR-MR" (T is trace; equivalent to 1% in RawData).
	# As in RawData, use the coefficient of infection: severity times the coefficient of the reaction
	infection <- function(x) {
		coef <- c(R=0.2, MR=0.4, M=0.6, MS=0.8, S=1)
		u <- unique(x[!is.na(x)])
		ci <- sapply(u, function(v) {
			if (!grepl("[A-Z]", v)) return(as.numeric(v))
			sev <- sub("^(T|[0-9.]+).*$", "\\1", v)
			react <- coef[strsplit(sub("^(T|[0-9.]+)", "", v), "-")[[1]]]
			ifelse(sev == "T", 1, as.numeric(sev)) * mean(react)
		})
		unname(ci[match(x, u)])
	}

	read_sheet <- function(sheet) {
		s <- as.data.frame(readxl::read_excel(f, sheet=sheet, col_names=FALSE, col_types="text", .name_repair="minimal"))
		names(s) <- paste0("X", 1:ncol(s))
		lab <- trimws(s[[4]])
		iloc <- which(lab == "Location")
		header <- grep("^Trait :", lab, value=TRUE)
		g <- s[grepl("^[0-9]+$", lab), ]
		# the columns with trials have the number of the location, such as "[22252]"
		pat <- "^\\[([0-9]+)\\]$"
		loc_no <- unlist(s[which(apply(s, 1, function(i) any(grepl(pat, i)))), ], use.names=FALSE)
		j <- grep(pat, loc_no)
		loc_no <- sub(pat, "\\1", loc_no[j])
		# number of observations/Occ
		obs <- unlist(s[iloc+1, j], use.names=FALSE)
		# Excel changed some of these to a date; for example, "6/59" (month/year) became 21702
		i <- grepl("^[0-9]+$", obs)
		obs[i] <- format(as.Date(as.integer(obs[i]), origin="1899-12-30"), "%m/%y")
		# "ind pachora" is "PACHORA" in Loc_data
		name <- substring(trimws(unlist(s[iloc, j], use.names=FALSE)), 5)
		x <- lapply(1:length(j), function(k) data.frame(
			sheet = sheet,
			column = k,
			Trait.name = trimws(sub("\\([^()]*\\)$", "", sub("^Trait :", "", header))),
			Value = trimws(g[[j[k]]]),
			Trial.name = trimws(sub("^Trial :", "", grep("^Trial :", lab, value=TRUE))),
			Occ = as.character(as.integer(sub("^.*/", "", obs[k]))),
			Loc_no = loc_no[k],
			Loc_name_no = loc$Loc_no[match(name[k], trimws(tolower(loc$Loc..Description)))],
			Cycle = cycle,
			# Not using CID and SID. In some sheets these are one row lower than the names
			Entry = trimws(g[[4]]),
			Gen_name = trimws(g[[5]]),
			selection_history = trimws(g[[6]])
		))
		x <- do.call(rbind, x)
		x$Value[x$Value %in% c("-", "--")] <- NA
		if (grepl("Coefficient_of_Infection", header)) {
			x$Value <- infection(x$Value)
		} else if (grepl("double_digit", header)) {
			# as in RawData, "75" is 7.5 and "7-" is 7
			x$Value <- as.numeric(sub("^([0-9])([0-9])$", "\\1.\\2", sub("-$", "", x$Value)))
		} else {
			x$Value <- as.numeric(x$Value)
		}
		x
	}

	x <- do.call(rbind, lapply(readxl::excel_sheets(f), read_sheet))
	x$selection_history[grepl("doesn't exist", x$selection_history)] <- NA

	# In some sheets the names of the locations and the Occ are shifted relative to the numbers of the locations.
	# The numbers are right: in 14HRWSN the values are the same as in MeanVal if the numbers are used; and in 10HPYT
	# the trial with 10 observations of agronomic score (22211; "10/62") has 10 values.
	# For these sheets, get the Occ for each location number from the other sheets
	same <- !is.na(x$Loc_name_no) & x$Loc_name_no == x$Loc_no
	shifted <- unique(x$sheet[!same])
	ref <- unique(x[!(x$sheet %in% shifted), c("Loc_no", "Occ")])
	ref <- ref[order(as.integer(ref$Occ)), ]
	for (sh in shifted) {
		k <- which(x$sheet == sh)
		cols <- unique(x[k, c("column", "Loc_no", "Occ")])
		occ <- rep(NA_character_, nrow(cols))
		for (no in unique(cols$Loc_no)) {
			i <- which(cols$Loc_no == no)
			r <- ref$Occ[ref$Loc_no == no]
			# more trials at this location than columns: use the ones that are in this sheet
			if (length(r) > length(i)) r <- r[r %in% cols$Occ]
			if (length(r) != length(i)) stop("cannot match the trials of location ", no, " in sheet ", sh)
			# trials are in the order of Occ
			occ[i] <- r
		}
		x$Occ[k] <- occ[match(x$column[k], cols$column)]
	}
	x$sheet <- x$column <- x$Loc_name_no <- NULL
	x
}


# Like proc_wheat, but with the location means in the summary workbook.
# cycle: the year of the nursery; it is not in the workbook
# use_env: TRUE if the EnvData and Loc_data files are of this nursery, and not of the one in the RawData file
proc_wheat_means <- function(ff, cycle, use_env=FALSE) {

	f <- grep("_|Empty", basename(ff), invert=TRUE)
	loc <- wheat_stations()
	if (use_env) {
		own <- read.csv(ff[grep("Loc_data.xls", basename(ff))], sep="\t", fileEncoding="latin1")
		# also use the other table because it has other names (12205 is "HOLETTA" or "HOLETTA - EIAR")
		# the first record for a location number is used for the name and coordinates
		loc <- carobiner::bindr(own, loc)
	}

	raw <- read_wheat_means(ff[f], cycle, loc)
	i <- match(raw$Loc_no, loc$Loc_no)
	if (anyNA(i)) stop("unknown location: ", paste(unique(raw$Loc_no[is.na(i)]), collapse="; "))
	raw$Country <- loc$Country[i]
	raw$Loc_desc <- trimws(loc$Loc..Description[i])

	env <- NULL
	if (use_env) {
		env <- read.csv(ff[grep("EnvData.xls", basename(ff))], sep="\t", fileEncoding="latin1")
		env$Trial.name <- raw$Trial.name[1]
	}

	d <- standardize_wheat(raw, loc, env)
	# not in the Loc_data files, see wheat_stations
	d$wide$geo_from_source[d$wide$location %in% c("C.D.R.I.", "Gwebi Vtc")] <- FALSE
	# remove the variables that are not in the workbook
	keep <- colSums(!is.na(d$wide)) > 0 | names(d$wide) == "yield_moisture" | names(d$wide) == "yield_isfresh"
	d$wide <- d$wide[, keep]
	d
}


# Stations in the summary workbooks of 42ESWYT, 10HPYT and 9HPAN, that do not have a Loc_data file of their own.
# From the Loc_data files of the other nurseries, except for
# - AICRP on Wheat: latitude and longitude were swapped in Loc_data
# - Gwebi VTC: not in Loc_data; coordinates from other Carob data
# - C.D.R.I.: not in Loc_data; the Crop Diseases Research Institute is at NARC, Islamabad, and has a substation in Murree
#   (https://www.parc.gov.pk). Used the coordinates of NARC, because in 10HPYT days to heading are similar (124; 128 at NARC).
#   It is not "CDRI Karachi"; that has another number (22615)
wheat_stations <- function() {
	m <- matrix(byrow=TRUE, ncol=6, c(
		"20003", "AFGHANISTAN", "DARUL AMAN RESEARCH STATION", 69.2, 34.55, 1803,
		"20033", "AFGHANISTAN", "PUZA-I-ESAN AGRI. RESEARCHH FA", 68.65, 36.08333, 673,
		"22016", "BANGLADESH", "BWMRI HEADQUATER", 88.66667, 25.73333, 40,
		"22009", "BANGLADESH", "DINAJPUR - WRC - BARI", 88.65, 25.63333, 30,
		"19129", "EGYPT", "GEMMEIZA  A.R.S.", 30.78333, 31.11667, 9,
		"19145", "EGYPT", "ISMALIA NILE AGRIC DEV", 32.26667, 30.36667, 14,
		"19123", "EGYPT", "NEW VALLEY", 30.53333, 25.45, 78,
		"19119", "EGYPT", "NOBARIA", 30.35, 30.38333, 6,
		"19103", "EGYPT", "SAKHA", 30.95, 31.0, 6,
		"19105", "EGYPT", "SHANDAWEEL", 31.66667, 26.6, 57,
		"19106", "EGYPT", "SIDS", 31.1, 29.06667, 28,
		"12201", "ETHIOPIA", "ASELA - KULUMSA - EIAR", 39.15, 8.0, 2180,
		"12205", "ETHIOPIA", "HOLETTA - EIAR", 38.5, 9.05, 2400,
		"12217", "ETHIOPIA", "SINANA QUARANTINE FIELD", 40.21667, 7.11667, 2400,
		"22306", "INDIA", "AICRP ON WHEAT", 77.7, 22.06667, 299,
		"22297", "INDIA", "ANGUTHI KAVERI SEED", 78.0, 27.26667, 170,
		"22270", "INDIA", "AURANGABAD - GANGAPUR - AJEET SEEDS LTD", 72.38333, 19.88333, 572,
		"22288", "INDIA", "BHADAWAL - IAS-BHU", 83.06667, 25.13333, 76,
		"22263", "INDIA", "GOKULWADI JALNA", 75.88333, 19.85, 550,
		"22231", "INDIA", "GURDASPUR -REST STN -  PUNJAB AGRIC UNIV", 75.4, 32.03333, 265,
		"22225", "INDIA", "HISSAR - DEPT. PLANT BREEDING - CCS HAU", 75.76667, 29.16667, 215,
		"22211", "INDIA", "INDORE - RS FARM - IARI", 75.83333, 22.61667, 600,
		"22303", "INDIA", "INDORE-EAGLE SEEDS & BIOTECH LIMITED", 76.01667, 22.83333, 553,
		"22276", "INDIA", "JABALPUR - LAKHANWADA - BISA", 79.98333, 23.16667, 412,
		"22234", "INDIA", "JABALPUR - LIVESTOCK FARM -JNKVV", 79.96667, 23.15, 412,
		"22223", "INDIA", "KANPUR - AZAD UNIV. OF AGRIC. TECH. K.", 80.4, 26.46667, 123,
		"22241", "INDIA", "KARNAL - ICAR IIWBR", 76.96667, 29.66667, 227,
		"22275", "INDIA", "LUDHIANA - LADHOWAL - BISA", 75.88333, 30.95, 246,
		"22208", "INDIA", "LUDHIANA -PUNJAB AGRICULTURAL UNIVERSITY", 75.86667, 30.93333, 247,
		"22206", "INDIA", "MPKV ARS - NIPHAD", 74.1, 20.1, 549,
		"22207", "INDIA", "NEW DELHI -  PUSA FARMS - IARI", 77.2, 28.58333, 228,
		"22305", "INDIA", "NIDHONA", 75.36667, 20.18333, 502,
		"22252", "INDIA", "PACHORA", 75.48333, 20.7, 207,
		"22210", "INDIA", "PANTNAGAR - CROP R.C. -G.B. PUA & T. P", 79.5, 29.0, 243,
		"22279", "INDIA", "PIDKHIR - IASBHU", 83.1, 25.18333, 76,
		"22214", "INDIA", "PUSA-IARI", 85.8, 25.86667, 51,
		"22282", "INDIA", "REG. RES. STATION - PAU", 74.96667, 30.28333, 211,
		"22277", "INDIA", "SAMASTIPUR - PUSA- BISA", 85.81667, 25.88333, 52,
		"22256", "INDIA", "SHRIRAM BIOSEEDS", 75.8, 30.9, 247,
		"22278", "INDIA", "SOTA CHANDAULI - IASBHU", 82.98333, 25.25, 72,
		"22269", "INDIA", "UAS - MAS DHARWARD", 74.98333, 15.48333, 556,
		"22213", "INDIA", "VARANASI - AGRIC FARM - BANARAS H. U.", 83.05, 25.3, 128,
		"22222", "INDIA", "VIJAPUR - CERW - S.D. AGRICULTURAL UNIV", 72.75, 23.58333, 126,
		"42146", "MEXICO", "CENEB - BED 2IR", -109.95, 27.4, 38,
		"42149", "MEXICO", "CENEB - BED LATE HEAT", -109.96667, 27.38333, 39,
		"42133", "MEXICO", "CIANO - DROUGHT", -109.91667, 27.38333, 38,
		"42140", "MEXICO", "CIANO-BED-5IR", -109.95, 27.41667, 38,
		"42141", "MEXICO", "CIANO-FLAT-5IR", -109.91667, 27.36667, 38,
		"22501", "NEPAL", "BHAIRAHWA - NWRP- NARC", 83.45, 27.5, 105,
		"22518", "NEPAL", "DIPAYAL SILGADHI", 80.91667, 29.25, 546,
		"22507", "NEPAL", "KABRE AGRIC. FARM", 86.11667, 27.1, 1700,
		"22504", "NEPAL", "KHUMALTAR A.R.I.", 85.33333, 27.83333, 1369,
		"22516", "NEPAL", "NAR - DASHARATHPUR", 81.76667, 28.8, 466,
		"22520", "NEPAL", "NEPAL ARC HILL CROPS", 87.0, 27.63333, 1750,
		"22629", "PAKISTAN", "ARID ZONE RES. INST.", 71.13333, 31.66667, 100,
		"22626", "PAKISTAN", "BANNU", 70.93333, 32.85, 285,
		"22639", "PAKISTAN", "BARANI AGRI. RES. STA. -  FATEHJANG", 72.56667, 33.55, 495,
		"22650", "PAKISTAN", "BARANI AGRIC. RES. ST.", 72.58333, 33.55, 495,
		"22652", "PAKISTAN", "BARDC, QUETTA", 66.95, 12.0, 1658,
		"22605", "PAKISTAN", "C.D.R.I.", 73.1, 33.75, NA,
		"22643", "PAKISTAN", "DERA GHAZI K. - GU", 70.63333, 30.01667, 129,
		"22653", "PAKISTAN", "DERA ISMAIL KHAN", 70.63333, 31.88333, 156,
		"22624", "PAKISTAN", "EXPTL. AREA DEPT. OF PLANT BRE", 72.98333, 31.36667, 200,
		"22607", "PAKISTAN", "ISLAMABAD - NARC", 73.1, 33.75, 683,
		"22646", "PAKISTAN", "MULTAN - UNIV. AGRIC. MULTAN", 71.75, 30.26667, 129,
		"22609", "PAKISTAN", "NIAB FAISALABAD", 73.08333, 31.41667, 117,
		"22649", "PAKISTAN", "NIFA EXP FARM", 71.7, 34.01667, 306,
		"22608", "PAKISTAN", "PIRSABAK", 71.98333, 33.98333, 340,
		"22606", "PAKISTAN", "QUETTA ARI SARIAB", 67.01667, 30.2, 1600,
		"22627", "PAKISTAN", "REGIONAL AGRIC. RES.", 71.66667, 28.4, 170,
		"22645", "PAKISTAN", "RESEARCH FARM", 72.46667, 34.11667, 317,
		"22620", "PAKISTAN", "SAKRAND", 68.05, 26.05, 31,
		"22604", "PAKISTAN", "TANDOJAM", 68.4, 25.38333, 28,
		"22648", "PAKISTAN", "TARNAB", 71.66667, 34.01667, 277,
		"22611", "PAKISTAN", "WHEAT RESEARCH INSTITUTE", 73.11667, 31.41667, 117,
		"12701", "SUDAN", "WAD MEDANI- GEZIRA RES. STN.-ARC", 33.48333, 14.4, 411,
		"21241", "TURKEY", "ADANA EAST MEDITERRANIAN AGR. RES. INST.", 35.36667, 36.9, 12,
		"21202", "TURKEY", "ADAPAZARI - SAKARYA MAIZE RES. INST.", 30.41667, 40.78333, 30,
		"21236", "TURKEY", "ANKARA UNIVERSTY HAYMANA", 33.0, 40.0, 960,
		"21234", "TURKEY", "BALCALI - SARICAM - ATLAS", 35.35, 37.05, 20,
		"21224", "TURKEY", "BATEM - AKSU - ANTALYA", 30.4, 36.93333, 10,
		"21231", "TURKEY", "GAP AGRIC. RESEARCH INSTITUTE", 38.81667, 37.16667, 400,
		"21238", "TURKEY", "GAP INTL AGRRES & TRAINING CTR", 40.26667, 37.88333, 861,
		"21210", "TURKEY", "IZMIR - AEGEAN REGIONAL A.R.I.", 27.08333, 38.58333, 20,
		"21225", "TURKEY", "KAHRAMANMARAS - ARS", 36.91667, 37.58333, 541,
		"21243", "TURKEY", "MEYA TOHUM", 40.08333, 38.16667, 680,
		"11117", "ZIMBABWE", "GWEBI VTC", 30.85, -17.7, NA
	))
	x <- data.frame(Loc_no=m[,1], Country=m[,2], Loc..Description=m[,3], Altitude=as.numeric(m[,6]))
	lon <- as.numeric(m[,4])
	lat <- as.numeric(m[,5])
	x$Long_degress <- abs(lon)
	x$Long_minutes <- 0
	x$Longitude <- ifelse(lon < 0, "W", "E")
	x$Lat_degress <- abs(lat)
	x$Lat_minutes <- 0
	x$Latitud <- ifelse(lat < 0, "S", "N")
	x
}
