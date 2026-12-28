# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# fallow_weeks: duration of fallow period prior to rice crop (weeks)
# lodging: percentage of field area lodged at last visit (%)
# molluscicide_dates: molluscicide application dates (terminag has the dates for the other pesticide classes)
# visit: crop health assessment visit ("1", "2", "2b", "3", "4")
# DVS: rice development stage code (10-100 per DP18 p. 9; decoded in growth_stage)
# water_status: field water status code (1-11 per DP18 p. 10)
# hill: sampled hill/quadrat number (1-10) within the plot
# tillers_hill: count of tillers per hill
# panicles_hill: count of panicles per hill
# leaves_tiller: mean number of leaves per tiller on the sampled hill
# injury: name of pest or disease injury (e.g. deadheart, whitehead, bugburn, leaf blast)
# organ: assessed plant unit (tiller, leaf, panicle, hill, insect)
# injury_count: count of injured organs per hill, injured hills per sub-area, or rat-injured tillers
# pest_injury_incidence: percentage of organs injured by animal pests (%)
# sweep: sweep-net sample number (1-5, each 10 strokes) in the 2011-2012 Form 2
# subarea: plot sub-area (A-E systemic/area injuries, A-C weeds, or "50 hills")
# weed_above_rating: weed cover rating above the rice canopy (0-4, DP18 p. 11)
# weed_below_rating: weed cover rating below the rice canopy (0-4, DP18 p. 11)
# weed_rank_broadleaved: dominance rank of broadleaved weeds (0=absent, 1=most frequent)
# weed_rank_grass: dominance rank of grass weeds
# weed_rank_sedge: dominance rank of sedge weeds
# weed_rank_small: dominance rank of small-leaved weeds
# stratum: stratum (1-3) of the 2015 WS rat injury form
# point: sampling point (1-8) of the 2015 WS rat injury form
# tillers_point: total tillers assessed at a rat-form sampling point

## NEW VALUES
# fungicide_product: edifenphos (Hinosan)
# pest_species: armyworm, birds, brown planthopper, defoliators, gall midge, golden apple snail,
#   green leafhopper, leafminer, planthoppers, rats, rice black bug, rice bug, rice caseworm,
#   rice grain bug, rice hispa, rice leaffolder, rice whorl maggot, thrips, white leafhopper,
#   whitebacked planthopper, zigzag leafhopper
# disease: bacterial leaf blight, bacterial leaf streak, bakanae, brown spot, dirty panicle,
#   false smut, leaf blast, leaf scald, narrow brown spot, neck blast, red stripe, rice grassy stunt,
#   rice orange leaf, rice ragged stunt, rice tungro, rice yellow dwarf, sheath rot, yellowing syndrome

carob_script <- function(path) {

"
RICE-PRE - a concept for crop health syndrome model

RICE-PRE, a concept for crop health syndrome model  Adam Sparks and Serge Savary  Background  Plant disease management recommendations are a central premise of botanic epidemiology. Because many rice growers and their extension support systems are increasingly unable to accurately diagnose crop health issues it is important to find other ways to make recommen- dations which will be useful in preventing crop yield losses.  RICE-PRE was inspired by the EPIPRE model created by Zadoks [1981]. The premise of RICE-PRE is based upon agroecologies of rice growing areas as defined by Andy Nelson (IRRI, SSD GIS and Remote Sensing Lab). For each agroecology there is a combination of two agricultural objectives from these three: a - maximum yield; b - maximum quality of grain; c - minimal environmental impact, and the season: wet or dry. The combination of these factors allows for the construction of a crop health syndrome profile for the production system whereby a 'prescription' can be made. The prescription being field operations and crop protection strategies for what we predict to be the major causes of yield reductions.  Statistical analysis of survey data from 456 lowland rice farmers' fields in tropical and sub-tropical Asia indicate that despite a broad range of environments and possible yield- reducing factors, very strong statistical links were indicated between these syndromes and the production situations [Savary et al., 2011].  RICE-PRE is meant to be    strategic (before the season starts),  based on strong statistical bases making use of observational survey data collected in South and Southeast Asia in 450 rice fields,  make use of prophylactic and preventive tools, especially resistant varieties,  but can make use of preventive chemical protection as well, when the risks involved are too high to be accepted,  based on the recently developed typology of rice ecologies developed at IRRI,  which we combine with agricultural objectives and externalities (positive or negative).

Bibliography  Serge Savary, Asimina Mila, Laetitia Willocquet, Paul Esker, Odile Carisse, and Neil McRoberts. Risk factors for crop health under global change and agricul- tural shifts: a framework of analyses using rice in tropical and subtropical asia as a model. Phytopathology, (ja), 2011. doi: 10.1094/PHYTO-07-10-0183. URL http://apsjournals.apsnet.org/doi/abs/10.1094/PHYTO-07-10-0183.  Jan C. Zadoks. EPIPRE: a disease and pest management system for winter wheat developed in the netherlands. EPPO Bulletin, 11(3):365-369, 1981. ISSN 1365-2338. doi: 10.1111/j.1365- 2338.1981.tb01945.x. URL http://dx.doi.org/10.1111/j.1365-2338.1981.tb01945.x.

Trials were conducted at IRRI starting in 2011 until current date of upload.

Trials were also conducted in conjunction with PhilRice at their stations,    Nueva Ecjia (NE),  Agusan del Norte (ADN), and  Negros (NEG).
"

issues <- "
	1. 24 restricted Dataverse files (11 IRRI 2014 WS raw workbooks, 1 IRRI 2015 DS workbook, 12 ADN 2012 FP/PRI workbooks, and the concept note PDF) were not downloaded; ADN 2012 DS/WS therefore only include the RICE-PRE treatment.
	2. Yields are missing for: IRRI 2012 DS (blank in Form 1), IRRI 2014 WS (restricted workbooks), PhilRice NE/ADN 2015 WS (\"WS2015 harvest data.gsheet\" is only a Google Sheets link) and 3 ADN 2015 DS plots.
	5. The 9 ADN 2014 DS workbooks report a whole-plot weight without a field area; a 750 m2 plot is assumed (see notes).
	3. Yield / harvest anomalies kept as reported for review:
	2014 WS PhilRice NE \"Famers practice II_1.xlsx\": 2nd crop-cut value is entered as 53 (vs 5600 and 5800 g/10 m2), likely missing two zeros (5300); included as reported.
	2015 WS IRRI ODK crop cut: primitive yield rep 4 has 674 kg/ha with three identical crop cuts.
	2015 DS IRRI harvest xlsx: plot 402 harvest moisture is 14.7% vs ~25% for all other plots.
	4. Fertilizer rates are missing (NA) for ODK-only seasons (IRRI 2014 WS, IRRI 2015 DS, all 2015 WS), 2014 DS ADN, 2013 WS ADN (except 2 plots), and 2014 WS / 2015 DS ADN (product weights per plot are given without plot area). Form 1 N/P/K rates follow the Philippine oxide convention (N-P2O5-K2O) and are converted to elemental P (/2.29) and K (/1.2051).
	5. The Philippine product \"16-20-0\" (ammonium phosphate) is recorded as fertilizer_type \"NP\"; terminag's \"NP\" is nitrophosphate (25-9-0), so the elemental rates were computed from the 16-20-0 grade printed in Form 1 and not from the terminag grade.
	6. Date typos corrected from station/season context:
	2011 WS IRRI (7 .xls files): Form 2 Visit 3/4 dates entered as 2010-09-14/24/28 -> corrected to 2011.
	2012 DS PhilRice Negros (9 .xls files): CED entered as 2012-12-27 (Visit 1 is 2012-02-09) -> corrected to 2011-12-27.
	2013 DS PhilRice NE: Form 2 Visit dates \"3/115/2013\" and \"4/116/2013\" -> corrected to \"2013-03-15\" / \"2013-04-16\".
	2014 DS PhilRice NE: Form 2 Visit 2/3 dates entered as 2013-03-12 / 2013-04-01 in 2 files -> corrected to 2014.
	2015 DS PhilRice ADN (\"Primitive R1_1.xls\"): Form 2 Visit 2 date entered as 2020-04-14 -> corrected to 2015-04-14.
	2015 WS PhilRice NE ODK: one assessment date \"10-Sep-04\" -> corrected to \"2015-09-10\".
	7. Duplicate/incomplete ODK submissions remain: 2015 DS IRRI FP rep 2 visit 2 submitted 3 times (PRI/RP rep 2 missing at visit 2); some 2015 DS visit 3 records dated 2015-04-13 (= visit 4 date); 2015 WS PhilRice NE FP visit 1 has rep 3 twice and no rep 2; 2015 WS rat form IRRI RP rep 1 stratum 3 point 4 has 2025 total tillers (likely a typo).
	8. Unlabeled ADN 2014 DS / 2014 WS / 2015 DS workbooks (\"Farmers Practice R1..3.xls\", \"Primitive R1..3.xls\", \"Rice Pre R1..3.xls\") have blank village/field fields; the station was assigned to PhilRice Agusan (ADN) from the chronological station upload sequence (ADN -> IRRI -> NE -> NEG) in the Dataverse manifest. One 2014 WS ADN file (\"Farmers practice R2.xls\") was overwritten/absent due to a case-insensitive filename collision on download.
	9. Form 2 injury rows labelled with abbreviations that the protocol and the abbreviation key do not define are not decoded and are left out of the long table: \"SB\" (29 sheets, 5 or fewer sweep-net counts), \"CB\" (24 sheets, 10 hill counts), \"CW\" (4 sheets, 10 leaf counts), \"MOTH\"/\"moth\" (4), \"LP\" (1) and \"Others [3]\" (106 sheets, counts out of 50 hills of an unnamed systemic disease).
	10. PhilRice Negros 2014 DS: the farmers' practice and the primitive yield workbook of replicate 4 both give \"Field no.\" 401; in the other Negros seasons the plot codes run x01 (FP), x02 (PRI) and x03 (RP), so one of the two is a transcription error. Kept as reported (2 records).
	12. Out-of-scale codes set to NA: one Form 2 visit has development stage 202 (scale 10-100) and two have water status 90 (scale 1-11). Kept as reported, because the intended value cannot be derived: one hill of the 2013 WS IRRI Form 2 reports 44 leaves per tiller (the next highest is 12), which inflates the leaf-injury denominator of that hill.
	13. \"Others [2]\" rows without a species name hold a non-zero count in 42 Form 2 sheets; the injury cannot be identified, so these counts are left out of the long table.
"

notes <- "
	PhilRice ADN 2014 DS: the field area is blank in all 9 workbooks; 750 m2 is assumed, the area stated in every other ADN season (yields 1.46-4.36 t/ha).
	Multi-season RICE-PRE station experiments (2011 WS - 2015 WS, 9 seasons) at IRRI Los Banos (Laguna) and three PhilRice
	stations (Central Experiment Station in Nueva Ecija, Agusan del Norte, and Negros Occidental), comparing three management
	packages: farmers' practice (FP), primitive yield (PRI), and RICE-PRE prescription (RP) in 3-4 replicates.
	Standardizes ALL downloadable data files: 252 Excel crop-health workbooks (Form 1 management/yield + Form 2 Visit 1-4
	hill/area/weed/insect assessments), the 2014 DS PhilRice NE ODK workbook (Crop_and_Injuries_Oct_23_2014_03_27.xlsx,
	which supplies Visits 1 & 4 complementing Excel Visits 2 & 3), 5 ODK CSVs (2014 WS - 2015 WS), and the 2015 DS IRRI harvest xlsx.
	Files whose names differ only by a \"_1\", \"_2\", \"_3\" suffix are not copies: the Dataverse holds one workbook per plot and
	season under the same name, and carobiner made the names unique on download. Station, season and year are therefore read
	from the workbook content (crop establishment date, field no., village) and not from the file name; all 252 workbooks
	resolve to a unique station x season x treatment x replicate, so none of them is a duplicate or an older version.
	Scales and abbreviations follow the bundled \"DP18_rev_survey_portfolio.pdf\" (Savary & Castilla 2009) and \"Crop Health Abbreviation Key.doc\".
	The Form 2 abbreviation \"LS\" is read as leaf scald: the 2013-2015 template that replaced it lists leaf scald (and not leaf smut) in the same position of the foliar disease block.
	Weed cover above and below the canopy is kept on the protocol's 0-4 class scale; the 2015 WS ODK form stores the class mid-points (0, 5, 15, 45, 80 %) and these were mapped back to the classes 0-4.
	Coordinates use recorded GPS where available (geo_from_source = TRUE) and station coordinates otherwise (geo_from_source = FALSE).
	DAP is computed from the crop establishment date and the assessment date.
	Not processed: Summary Visit 1-4 and Synthesis sheets in the Excel workbooks: redundant formula summaries of Form 1 and Form 2.
	Not processed: Individual crop-cut sub-samples (3 cuts per plot in Form 1, RICE_PRE_Crop_Cut.csv, RICEPRE 2015DS- harvest.xlsx): averaged to plot-level yield (kg/ha at 14% MC); individual cut weights not stored separately.
	Not processed: Form 1 chemical dose/volume strings (mixed tank-load units), landform and known soil problem check boxes (always irrigated / no problem), the A-B-C point marks behind the crop status rating, and the tillers per sqm entered in Form 1 (a derived value).
	Not processed: the free text in \"Field no.\" where it is not a plot code: it only repeats station, treatment and replicate (\"PHILRICE ADN_FP1\", \"NE_RICE-PRE2\"); plot_id holds the 3-digit plot code of the stations that use one.
	Not processed: Form 2 \"das\"/\"dat\" cells: they do not agree with the sowing and assessment dates in the same sheet.
	Not processed: Form 2 free-text \"Others [2]\" remarks, beneficial insect remarks, and the ODK area_pest_others / area_disease_others free text (a golden apple snail note on 20% of the area in 3 records of the 2014 WS ODK form).
	Not processed: Non-data reference documents: DP18_rev_survey_portfolio.pdf, RICE-PRE Generic Protocol.docx, RICE-PRE Prescriptions.doc, Snail management.doc, Crop Health Abbreviation Key.doc, WS2015 harvest data.gsheet (broken link), Icon (0 bytes).
"

	uri <- "doi:10.7910/DVN/VZP5CG"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = NA,
		project = "RICE-PRE",
		design = "randomized complete block; 3 management packages x 3-4 replicates per station and season",
		data_type = "experiment",
		treatment_vars = "treatment",
		response_vars = "yield;disease_incidence;pest_incidence;pest_injury_incidence;injury_count",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5",
		carob_completion = 90
	)

	bn <- basename(ff)

	## ---- lookup tables ----
	trt_map <- c(
		"Farmers' Practice"="farmers' practice", "FPRAC"="farmers' practice", "Farmer's practice"="farmers' practice",
		"Primitive Yield"="primitive yield", "PRIY"="primitive yield", "Primitive yield"="primitive yield",
		"RICE-PRE"="RICE-PRE", "RPRE"="RICE-PRE", "RICE PRE"="RICE-PRE"
	)
	# development stages (DVS) from DP18 p. 9 and "Crop Health Abbreviation Key.doc"
	dvs_map <- c(
		"10"="seedling", "20"="tillering", "30"="stem elongation/panicle initiation", "40"="booting",
		"50"="heading", "60"="flowering", "70"="milk", "80"="dough", "90"="ripening", "100"="fully mature"
	)
	# fertilizer products named in Form 1, with their N-P2O5-K2O grade
	fert_key <- utils::read.csv(strip.white=TRUE, sep="|", text="pattern|fertilizer_type|N|P2O5|K2O
14-14-14;t14;complete|NPK|0.14|0.14|0.14
16-20-0;ammonium phosphate|NP|0.16|0.20|0.00
urea;46-0-0|urea|0.46|0.00|0.00
21-0-0;ammosul|DAS|0.21|0.00|0.00
0-0-60;kcl;mop;muriate|KCl|0.00|0.00|0.60")
	fert_key$pattern <- gsub(";", "|", fert_key$pattern)
	# pesticide brands (Philippine FPA registrations) -> class and active ingredient(s)
	pest_key <- utils::read.csv(strip.white=TRUE, sep="|", text="pattern|kind|product
machete|herbicide|butachlor
nominee|herbicide|bispyribac-sodium
pyanchor|herbicide|pyribenzoxim
agroxone|herbicide|mcpa
exceed;advance;rouge;rogue|herbicide|butachlor; propanil
brodan|insecticide|chlorpyrifos; fenobucarb
cymbush;cypermethrin|insecticide|cypermethrin
cartap|insecticide|cartap
virtako|insecticide|chlorantraniliprole; thiamethoxam
contact insecticide|insecticide|unknown
armure;amure|fungicide|difenoconazole; propiconazole
score;difenocono|fungicide|difenoconazole
kocide;^kop$|fungicide|copper hydroxide
fungitox|fungicide|thiophanate-methyl
hinosan|fungicide|edifenphos
baylu;shatter|molluscicide|niclosamide
kuhol;metaldehyde|molluscicide|metaldehyde
molluscicide|molluscicide|unknown")
	pest_key$pattern <- gsub(";", "|", pest_key$pattern)
	# Form 2 injury rows (2011-2012 abbreviations and 2013-2015 full names) and the matching
	# ODK column names. "unit" is the sample unit the counts refer to: "hill" = each of the
	# 10 sampled hills, "area" = each of the 5 field areas A-E, "fifty" = out of 50 hills.
	# Rows in the sweep-net block of Form 2 are read as 5 sweep samples whatever their unit.
	inj_key <- utils::read.csv(strip.white=TRUE, sep="|", na.strings="", text="alias|injury|organ|unit|pest_species|disease
SNL|golden apple snail injury|hill|hill|golden apple snail|
gas|golden apple snail injury|hill|area|golden apple snail|
DH;Deadheart;pest_deadheart;pest_deadheartstemborer|deadheart|tiller|hill|stem borer|
pest_deadheartblackbug|deadheart|tiller|hill|rice black bug|
WH;Whitehead;pest_whitehead;pest_whiteheadstemborer|whitehead|panicle|hill|stem borer|
pest_whiteheadblackbug|whitehead|panicle|hill|rice black bug|
GM;Silvershoot;pest_silvershoot|silvershoot|tiller|hill|gall midge|
RT;Rat;RAT;pest_rat|rat injury|tiller|hill|rats|
WM;Whorl maggot;pest_whorlmaggot|whorl maggot injury|leaf|hill|rice whorl maggot|
LF;Leaffolder;pest_leaffolder;others LF;Others [2]LF;Others [2] LF|leaffolder injury|leaf|hill|rice leaffolder|
LM;Leafminer;pest_leafminer;Others [2]LM;Others [2] LM;Others [2]  LM;Others Defoliators [2] LM|leafminer injury|leaf|hill|leafminer|
Rice hispa;pest_ricehispa|rice hispa injury|leaf|hill|rice hispa|
pest_thrip;pest_thrips|thrips injury|leaf|hill|thrips|
DEF;Others Defoliators [2];Others(defoliators)[2];pest_defoliators|defoliator injury|leaf|hill|defoliators|
pest_ricebug|rice bug injury|panicle|hill|rice bug|
pest_ricegrainbug|rice grain bug injury|panicle|hill|rice grain bug|
pest_bird;Others [2]Bird;Others [2]BIRD DAMAGE|bird injury|panicle|hill|birds|
BlB;Bacterial Leaf blight;disease_bacterialleafblight|bacterial leaf blight|leaf|hill||bacterial leaf blight
BLS;Bacterial leaf streak;disease_bacterialleafstreak|bacterial leaf streak|leaf|hill||bacterial leaf streak
BS;Brown spot;disease_brownspot|brown spot|leaf|hill||brown spot
LB;Leaf blast;disease_leafblast|leaf blast|leaf|hill||leaf blast
LS;Leaf scald;disease_leafscald|leaf scald|leaf|hill||leaf scald
NBS;Narrow brown spot;disease_narrowbrownspot|narrow brown spot|leaf|hill||narrow brown spot
RS;Red stripe;disease_redstripe|red stripe|leaf|hill||red stripe
ShB;Sheath blight;disease_sheathblight|sheath blight|tiller|hill||sheath blight
ShR;Sheath rot;disease_sheathrot|sheath rot|tiller|hill||sheath rot
SR;disease_stemrot|stem rot|tiller|hill||stem rot
disease_bakanae|bakanae|tiller|hill||bakanae
FSm;False smut;disease_falsesmut|false smut|panicle|hill||false smut
NB;Neck blast;disease_neckblast|neck blast|panicle|hill||neck blast
DP;Dirty panicle;disease_dirtypanicle|dirty panicle|panicle|hill||dirty panicle
Bugburn;bugburn|bugburn|hill|area|rice black bug|
Hopperburn;hopperburn|hopperburn|hill|area|planthoppers|
RTD|rice tungro|hill|fifty||rice tungro
Rice tungro;tungro|rice tungro|hill|area||rice tungro
Grassy stunt;grassy|rice grassy stunt|hill|area||rice grassy stunt
Ragged stunt;ragged|rice ragged stunt|hill|area||rice ragged stunt
Yellowing syndrome;yellowing|yellowing syndrome|hill|area||yellowing syndrome
orangeleaf;oramgeleaf|rice orange leaf|hill|area||rice orange leaf
yellowdwarf|rice yellow dwarf|hill|area||rice yellow dwarf
BPH|brown planthopper|insect|hill|brown planthopper|
WPH|whitebacked planthopper|insect|hill|whitebacked planthopper|
AW;Others [2] AW;Others [2 AW]|armyworm|insect|hill|armyworm|
RB;others RB;othersRB;Others [2] RB;Others [2]RB|rice bug|insect|hill|rice bug|
RBB|rice black bug|insect|hill|rice black bug|
WSB|stem borer|insect|hill|stem borer|
GLH;Others [2] GLH;Others [2]GLH;Others [2 ] GLH|green leafhopper|insect|hill|green leafhopper|
WLH|white leafhopper|insect|hill|white leafhopper|
RC|rice caseworm|insect|hill|rice caseworm|
ZZ;ZLH;Zigzag;ZLH[2];Others [2]Zigzag;Others [2]ZZ;Others [2] ZZ;Others [2] zz;Others [2]ZLH;Others [2] ZLH;Others [2]ZPH;Others [2] ZPH;Others [2]ZigzagPH|zigzag leafhopper|insect|hill|zigzag leafhopper|")
	inj_key$alias <- strsplit(inj_key$alias, ";")
	inj_key <- data.frame(key=tolower(unlist(inj_key$alias)),
		inj_key[rep(seq_len(nrow(inj_key)), lengths(inj_key$alias)), -1], row.names=NULL)
	# station coordinates for the Excel seasons without per-file GPS:
	# IRRI_LB, PhilRice_NE and PhilRice_ADN = mean of the GPS measured in this dataset;
	# PhilRice_Negros (Cansilayan, Murcia, Negros Occidental) = Wikimapia/PhilAtlas station coordinates
	geo <- data.frame(
		station = c("IRRI_LB", "PhilRice_NE", "PhilRice_ADN", "PhilRice_Negros"),
		adm1 = c("Laguna", "Nueva Ecija", "Agusan del Norte", "Negros Occidental"),
		adm2 = c("Los Ba\u00f1os", "Science City of Mu\u00f1oz", "Remedios T. Romualdez", "Murcia"),
		location = c("IRRI, Los Ba\u00f1os", "PhilRice Central Experiment Station, Maligaya",
			"PhilRice Agusan, Basilisa", "PhilRice Negros, Cansilayan"),
		lat_fb = c(14.1650, 15.6743, 9.0660, 10.5622),
		lon_fb = c(121.2610, 120.8946, 125.5865, 122.9925),
		unc_fb = c(500, 500, 500, 1000),
		src_fb = c("dataset station GPS mean", "dataset station GPS mean",
			"dataset station GPS mean", "Wikimapia/PhilAtlas")
	)

	## ---- helpers used to read the Excel forms ----
	# Form 1 and Form 2 are paper forms transcribed into Excel: the value of a field sits in
	# the cells to the right of its printed label. "cright" returns the cells to the right of
	# the first cell matching "pat" (searching row by row), within the first "upto" columns.
	cright <- function(m, pat, upto=ncol(m)) {
		i <- which(matrix(grepl(pat, m, ignore.case=TRUE), nrow(m)), arr.ind=TRUE)
		if (!nrow(i)) return(character())
		i <- i[order(i[, 1], i[, 2]), , drop=FALSE][1, ]
		j <- seq_len(ncol(m))
		m[i[1], j > i[2] & j <= upto]
	}
	# first filled cell to the right of a label
	cval <- function(m, pat, upto=ncol(m)) {
		x <- cright(m, pat, upto)
		x <- x[nzchar(x)]
		if (length(x)) x[1] else NA_character_
	}
	# TRUE if one of the four cells next to a label carries a tick
	cchk <- function(m, pat) any(tolower(head(cright(m, pat), 4)) %in% c("x", "/", "1", "yes"))
	# numeric value of a cell, after removing a trailing unit ("12.5 kg/plot", "750 sq.m", "4 weeks")
	cnum <- function(x) {
		s <- trimws(sub("\\s*(days?|weeks?|%|kg/plot|kg|sq\\.?\\s?m\\.?|sg\\.?\\s?m\\.?|g/10 ?sqm)$", "", trimws(x), ignore.case=TRUE))
		as.numeric(ifelse(grepl("^-?[0-9]+(\\.[0-9]+)?([eE][+-]?[0-9]+)?$", s), s, NA_character_))
	}
	# Excel serials and text dates; two isolated Form 2 typos are corrected first (ISSUES 6)
	cdate <- function(x) {
		s <- sub("-Oc,", "-Oct,", sub("^4/116/2013$", "4/16/2013", sub("^3/115/2013$", "3/15/2013", trimws(x))), ignore.case=TRUE)
		d <- as.character(carobiner::parse_dates(s, ambiguous="mdy"))
		ifelse(is.na(d) | d < "2010-01-01" | d > "2017-12-31", NA_character_, d)
	}
	# rice variety names, with the spelling variants used across stations
	cvariety <- function(x) {
		x <- trimws(x)
		x[x %in% c("", "Traditional variety", "Modern variety", "Hybrid variety")] <- NA_character_
		x <- sub("\\s+(GS|RS)$", "", x)
		x <- gsub("NSIC\\s*Rv\\s*222", "NSIC Rc222", x, ignore.case=TRUE)
		x <- gsub("NSIC\\s*(Rc\\s*)?222", "NSIC Rc222", x, ignore.case=TRUE)
		x <- gsub("^(Rc\\s*)?222$", "NSIC Rc222", x, ignore.case=TRUE)
		x <- gsub("NSIC\\s*Rc\\s*238", "NSIC Rc238", x, ignore.case=TRUE)
		gsub("(PSB|NSIC)\\s*Rc\\s*18", "PSB Rc18", x, ignore.case=TRUE)
	}
	# overall crop status from the A+B+C point marks of DP18 p. 8
	cstatus <- function(x) {
		x <- as.numeric(x)
		as.character(cut(x, c(-Inf, 5.5, 7.5, 11.5, 14.5, Inf),
			labels=c("very poor", "poor", "average", "good", "very good")))
	}

	## ---- f: files ----
	# 252 Excel crop-health workbooks (Form 1 + Form 2 Visit 1..4)
	fxl <- ff[grepl("\\.xlsx?$", bn, ignore.case=TRUE) &
		!bn %in% c("Crop_and_Injuries_Oct_23_2014_03_27.xlsx", "RICEPRE 2015DS- harvest.xlsx")]
	f1 <- ff[bn == "RICEPRE_CropHealth_2014WS_2014_10_02_23_32_28_completedata.csv"]
	f2 <- ff[bn == "RICEPRE_CropHealth_2014WS_2015_04_21_23_40_32.csv"]
	f3 <- ff[bn == "_home_formcontroller_ODK_briefcase_RICEPRE_Crop_and_Injuries.csv"]
	f4 <- ff[bn == "_home_formcontroller_ODK_briefcase_RICEPRE_Rat_Injuries.csv"]
	f5 <- ff[bn == "_home_formcontroller_ODK_briefcase_RICE_PRE_Crop_Cut.csv"]
	f6 <- ff[bn == "RICEPRE 2015DS- harvest.xlsx"]
	f7 <- ff[bn == "Crop_and_Injuries_Oct_23_2014_03_27.xlsx"]

	## ---- r: reads ----
	# ODK crop health form, IRRI Los Banos, 2014 wet season
	r1 <- read.csv(f1, check.names=FALSE, na.strings=c("", "n/a"))
	# same ODK form name ("2014WS"), but visits Feb-Apr 2015: IRRI Los Banos, 2015 dry season
	r2 <- read.csv(f2, check.names=FALSE, na.strings=c("", "n/a"))
	# ODK crop and injuries form, 2015 wet season, IRRI, PhilRice NE and PhilRice ADN
	r3 <- read.csv(f3, check.names=FALSE, na.strings="")
	# ODK rat injury form, 2015 wet season (3 strata x 8 sampling points)
	r4 <- read.csv(f4, check.names=FALSE, na.strings="")
	# ODK crop cuts, 2015 wet season (3 x 10 m2 per plot, adjusted to 14% MC in the form)
	r5 <- read.csv(f5, check.names=FALSE)
	# plot harvest, IRRI 2015 dry season
	r6 <- carobiner::read.excel(f6, sheet="per plot")
	# ODK Visits 1 & 4 for PhilRice NE 2014 DS (complements Excel Visits 2 & 3)
	r7 <- carobiner::read.excel(f7, col_types="text")
	r7$`_uuid` <- paste0("oct2014_", seq_len(nrow(r7)))

	## ---- d: one Excel workbook = one plot in one season ----
	# Reads Form 1 (management and yield, one row of "wide") and each Form 2 Visit sheet
	# (visit, 10 hills, 5 field areas, 5 sweep samples and 3 weed areas) of one workbook.
	parse_workbook <- function(f) {
		fn <- basename(f)
		shs <- readxl::excel_sheets(f)
		# three workbooks hold a second, older copy of Form 1 and Form 2 Visit 1 on sheets named
		# "Form1" / "Form2 Visit 1" (without the space); only the current sheets are read
		s1 <- as.matrix(carobiner::read.excel(f, sheet=grep("^form 1$", shs, ignore.case=TRUE, value=TRUE)[1],
			col_names=FALSE, col_types="text"))
		s1[is.na(s1)] <- ""
		s1 <- trimws(s1)
		nc <- ncol(s1)

		# treatment and replicate from the file name
		trt <- if (grepl("^(FP|FPR|Famers|Farmers)", fn, ignore.case=TRUE) || grepl("_FP", fn, ignore.case=TRUE)) {
			"farmers' practice"
		} else if (grepl("^(PRI|PP|PPR|Primitive)", fn, ignore.case=TRUE) || grepl("_PRI", fn, ignore.case=TRUE)) {
			"primitive yield"
		} else {
			"RICE-PRE"
		}
		# Roman numeral reps (PhilRice NE: "Famers practice II_1.xlsx"), rep in the file name
		# (Negros: "FP_1.xlsx"), plot code (101, 202, 303, 403) or "REP n" in the village field
		fnb <- sub("_[0-9]$", "", sub("\\.xlsx?$", "", fn))
		fld <- cval(s1, "Field no")
		vil <- cval(s1, "Village name")
		rep <- if (grepl("^(FP|PRI|RP|PP)_([1-4])$", fnb)) {
			sub("^(?:FP|PRI|RP|PP)_([1-4])$", "\\1", fnb)
		} else if (grepl("\\bIII\\b", fnb)) { "3"
		} else if (grepl("\\bII\\b", fnb)) { "2"
		} else if (grepl("\\bI\\b", fnb)) { "1"
		} else if (grepl("(FP|PRI|RP|RICEPRE|PP)R?([1-4])", fnb, ignore.case=TRUE)) {
			sub(".*?(?:FP|PRI|RP|RICEPRE|PP)R?([1-4]).*", "\\1", fnb, ignore.case=TRUE)
		} else if (grepl("R([1-4])", fnb)) {
			sub(".*?R([1-4]).*", "\\1", fnb)
		} else if (grepl("[_ ]([1-4])[0-9]{2}", fnb)) {
			sub(".*[_ ]([1-4])[0-9]{2}.*", "\\1", fnb)
		} else if (!is.na(vil) && grepl("(?:REP|Replication)\\s*([1-4])", vil, ignore.case=TRUE)) {
			sub(".*?(?:REP|Replication)\\s*([1-4]).*", "\\1", vil, ignore.case=TRUE)
		} else if (!is.na(fld) && grepl("^([1-4][0-9]{2})", fld)) {
			substr(fld, 1, 1)
		} else NA_character_

		# the station: file name and field no. take precedence over the copy-pasted template village text
		farmer <- cval(s1, "Farmer's name")
		sig <- paste(fn, ifelse(is.na(fld), "", fld), ifelse(is.na(farmer), "", farmer))
		vil0 <- ifelse(is.na(vil), "", vil)
		station <- if (grepl("IRRI|WS2013|RICEPRE_DS2014|Bethany", sig, ignore.case=TRUE) || grepl("IRRI|Los Banos", vil0, ignore.case=TRUE)) {
			"IRRI_LB"
		} else if (grepl("\\bNE\\b|_NE\\b|NE_|Marquez", sig, ignore.case=TRUE) || grepl("^(Famers|Primitive  ?|Rice pre) I", fn) || grepl("Nueva Ecija|Maligay|PhilRice-CES", vil0, ignore.case=TRUE)) {
			"PhilRice_NE"
		} else if (grepl("ADN|\\bAND_|Ortiz|DOC GERRY|^(Farmers [Pp]ractice|Primitive|Rice ?Pre)[- ]R[1-3]", sig, ignore.case=TRUE) || grepl("Agusan|ADN|Basilisa", vil0, ignore.case=TRUE)) {
			"PhilRice_ADN"
		} else if (grepl("NEG|ENDINO|Cherry|Negros|^(FP|PRI|RP|PP|FPR|PPR|RPR)[_1-4]", sig, ignore.case=TRUE) || grepl("Negros|Cansilayan", vil0, ignore.case=TRUE)) {
			"PhilRice_Negros"
		} else {
			NA_character_
		}

		area_raw <- cval(s1, "Approximate field area", upto=12)
		# the area is in ha unless the cell says "sq.m"/"sg.m"
		area_ha <- ifelse(!is.na(area_raw) & grepl("sq|sg", area_raw, ignore.case=TRUE), cnum(area_raw) / 10000, cnum(area_raw))
		# nine PhilRice ADN workbooks of 2014 DS leave the field area blank; the other
		# ADN seasons all state 750 m2, which gives yields in the range of those seasons
		if (is.na(area_ha) && !is.na(station) && (station == "PhilRice_ADN")) area_ha <- 0.075

		# coordinates: decimal degrees in most workbooks, degrees-minutes-seconds in a few
		lat_raw <- cval(s1, "Latitude", upto=17)
		lon_raw <- cval(s1, "Longitude")
		dms <- !is.na(lat_raw) && grepl("[\u00b0'\"]", lat_raw)
		lat <- if (dms) carobiner::dms_to_dd(lat_raw, default_hem="N") else cnum(lat_raw)
		lon <- if (dms) carobiner::dms_to_dd(lon_raw, default_hem="E") else cnum(lon_raw)

		prev <- tolower(cval(s1, "Previous crop", upto=20))
		# "Transplanted" / "Direct-seeded" check boxes, and the stand entered under either of them
		hills_sqm <- cnum(cval(s1, "No\\. of plants per sqm", upto=19))
		if (is.na(hills_sqm)) hills_sqm <- cnum(cval(s1, "No\\. of hills per sqm", upto=19))
		ced <- cdate(cval(s1, "Crop establishment date", upto=22))

		# inorganic fertilizer: Form 1 either reports N, P2O5 and K2O in kg/ha per split (N1..K4,
		# with the totals in Ntot/Ptot/Ktot), or kg of product per plot (PhilRice NE 2013-2014 DS
		# and ADN 2013-2015, with the product named to the right of the rate).
		man_raw <- cval(s1, "Manure")
		man <- ifelse(!is.na(man_raw) & tolower(man_raw) %in% c("none", "0", "no"), 0, cnum(man_raw))
		fert_none <- cchk(s1, "Fertilizer input")
		Ntot <- cnum(cval(s1, "^Ntot$"))
		Ptot <- cnum(cval(s1, "^Ptot$"))
		Ktot <- cnum(cval(s1, "^Ktot$"))
		# split rates (columns 10-15) and product names (columns 19 and beyond) of the N1..K4 block
		spl <- data.frame(label=character(), rate=character(), product=character())
		r_ntot <- which(apply(s1, 1, function(v) any(grepl("^Ntot$", v))))
		if (length(r_ntot) && r_ntot[1] > 1L && nc >= 10L) {
			rr <- max(1L, r_ntot[1] - 13L):(r_ntot[1] - 1L)
			rate <- apply(s1[rr, 10:min(15L, nc), drop=FALSE], 1, function(v) { v <- v[nzchar(v)]; if (length(v)) v[1] else NA_character_ })
			prod <- if (nc >= 19L) apply(s1[rr, 19:nc, drop=FALSE], 1, function(v) {
				v <- v[nzchar(v) & !grepl("^[NPK][1-4]$", v)]; if (length(v)) v[1] else NA_character_ }) else NA_character_
			spl <- data.frame(label=s1[rr, min(9L, nc)], rate=rate, product=prod)
			spl <- spl[grepl("^[NPK][1-4]$", spl$label), ]
			# 15 workbooks write the product weight into the product cell ("14-14-14 =12.375 kg")
			i <- is.na(cnum(spl$rate)) & grepl("[0-9]\\s*kg", spl$product, ignore.case=TRUE)
			spl$rate[i] <- paste(sub(".*?([0-9.]+)\\s*kg.*", "\\1", spl$product[i], ignore.case=TRUE), "kg/plot")
		}
		# fertilizer_type and the elemental rate of each named product
		pm <- fert_key[rep(seq_len(nrow(fert_key)), each=nrow(spl)), ]
		pm$i <- rep(seq_len(nrow(spl)), nrow(fert_key))
		pm <- pm[vapply(seq_len(nrow(pm)), function(j) grepl(pm$pattern[j], tolower(spl$product[pm$i[j]])), logical(1)), ]
		ftype <- if (nrow(pm)) paste(unique(pm$fertilizer_type), collapse="; ") else NA_character_
		N_kg <- P_kg <- K_kg <- NA_real_
		if (!is.na(Ntot) || !is.na(Ptot) || !is.na(Ktot)) {
			N_kg <- Ntot
			P_kg <- Ptot / 2.29
			K_kg <- Ktot / 1.2051
		} else if (fert_none) {
			N_kg <- 0; P_kg <- 0; K_kg <- 0; ftype <- "none"
		} else if (any(!is.na(spl$rate))) {
			# per-plot product weights are recognised by the "kg/plot" unit in the cell, or by
			# the PhilRice NE convention of repeating the same complete-fertilizer weight on N1/P1/K1
			rate <- cnum(spl$rate)
			n1 <- rate[spl$label == "N1"]
			p1 <- rate[spl$label == "P1"]
			per_plot <- any(grepl("kg|plot", spl$rate, ignore.case=TRUE)) ||
				(!is.na(area_ha) && abs(area_ha - 0.083) < 0.002 && length(n1) && length(p1) &&
					!is.na(n1[1]) && n1[1] %in% c(20.8, 24.9, 29.1) && !is.na(p1[1]) && p1[1] == n1[1])
			if (per_plot) {
				# one application of one product per (split, product) pair; the complete fertilizer
				# is repeated on the N, P and K rows of a split and must be counted only once
				pm$rate <- rate[pm$i]
				pm$split <- sub("^[NPK]", "", spl$label[pm$i])
				pm <- pm[!is.na(pm$rate) & !duplicated(pm[, c("split", "fertilizer_type")]), ]
				if (nrow(pm) && !is.na(area_ha) && area_ha > 0) {
					N_kg <- round(sum(pm$rate * pm$N) / area_ha, 2)
					P_kg <- sum(pm$rate * pm$P2O5) / area_ha / 2.29
					K_kg <- sum(pm$rate * pm$K2O) / area_ha / 1.2051
				}
			} else {
				# already kg N, P2O5 and K2O per ha per split
				N_kg <- if (all(is.na(rate[grepl("^N", spl$label)]))) NA_real_ else sum(rate[grepl("^N", spl$label)], na.rm=TRUE)
				P_kg <- sum(rate[grepl("^P", spl$label)], na.rm=TRUE) / 2.29
				K_kg <- sum(rate[grepl("^K", spl$label)], na.rm=TRUE) / 1.2051
			}
		}
		# dates of the N1..K4 applications
		r_fdate <- which(apply(s1, 1, function(v) any(grepl("Date of application", v))))
		fdates <- if (length(r_fdate) && nc >= 11L) {
			d <- cdate(as.vector(s1[(r_fdate[1] + 1L):min(nrow(s1), r_fdate[1] + 12L), 10:min(13L, nc)]))
			paste(sort(unique(d[!is.na(d)])), collapse="; ")
		} else ""

		# pesticides: up to 6 chemicals with their application dates, and the IU/HU/FU
		# counts of insecticide, herbicide and fungicide applications
		r_chem <- which(apply(s1, 1, function(v) any(grepl("Name of chemical", v))))
		chem <- cdt <- character()
		if (length(r_chem) && nc >= 10L) {
			rr <- (r_chem[1] + 1L):min(nrow(s1), r_chem[1] + 6L)
			chem <- apply(s1[rr, 10:min(24L, nc), drop=FALSE], 1, function(v) {
				v <- v[nzchar(v) & !grepl("^[1-6]$|^Rate|^\\(g or ml", v)]; if (length(v)) v[1] else "" })
			r_pd <- r_fdate[r_fdate > r_chem[1]]
			cdt <- if (length(r_pd)) cdate(apply(s1[(r_pd[1] + 1L):min(nrow(s1), r_pd[1] + 6L), 10:min(13L, nc), drop=FALSE], 1,
				function(v) { v <- v[nzchar(v)]; if (length(v)) v[1] else NA_character_ })) else rep(NA_character_, length(rr))
			chem <- chem[seq_along(rr)]
			cdt <- cdt[seq_along(rr)]
		}
		pp <- pest_key[rep(seq_len(nrow(pest_key)), each=length(chem)), ]
		pp$i <- rep(seq_along(chem), nrow(pest_key))
		pp <- pp[vapply(seq_len(nrow(pp)), function(j) grepl(pp$pattern[j], tolower(chem[pp$i[j]])), logical(1)), ]
		cls <- c("insecticide", "herbicide", "fungicide", "molluscicide")
		p_n <- sapply(cls, function(k) length(unique(pp$i[pp$kind == k])))
		p_prod <- sapply(cls, function(k) paste(unique(unlist(strsplit(pp$product[pp$kind == k], "; "))), collapse="; "))
		p_date <- sapply(cls, function(k) paste(sort(unique(cdt[pp$i[pp$kind == k]])), collapse="; "))
		pest_none <- cchk(s1, "Pesticide use")
		# IU/HU/FU hold the number of applications, or only a tick
		iu <- cnum(c(cval(s1, "^IU$", upto=14), cval(s1, "^HU$", upto=18), cval(s1, "^FU$", upto=22)))
		p_times <- ifelse(!is.na(iu[1:3]), iu[1:3], ifelse(p_n[1:3] > 0, p_n[1:3], ifelse(pest_none, 0, NA)))
		p_times <- c(p_times, ifelse(p_n[4] > 0, p_n[4], ifelse(pest_none, 0, NA)))

		# yield: three 10 m2 crop cuts (DP18 p. 8), dried to 14% moisture. Form 1 holds either
		# a single already-averaged t/ha cell, the three cuts in t/ha at 14% MC, the three cut
		# weights in g per 10 m2 (= kg/ha) at the measured MC, or a whole-plot weight in kg.
		r_yld <- which(apply(s1, 1, function(v) any(grepl("Yield", v))))[1]
		r_mc <- which(apply(s1, 1, function(v) any(grepl("Moisture [Cc]ontent", v))))[1]
		ycols <- intersect(c(14L, 18L, 22L, 27L), seq_len(nc))
		yraw <- s1[r_yld, ycols]
		ynum <- cnum(yraw)
		mc <- if (is.na(r_mc)) rep(NA_real_, length(ycols)) else cnum(s1[r_mc, ycols])
		y10 <- if (nc >= 10L) cnum(s1[r_yld, 10L]) else NA_real_
		ok <- !is.na(ynum) & ynum > 0
		yld <- NA_real_
		if (!is.na(y10) && y10 > 0) {
			# single summary cell, already adjusted to 14% MC; 2012 DS Negros entered kg/10 m2
			# into a g/10 m2 formula, so the result is ~0.003-0.005 instead of 3-5 t/ha
			yld <- if (y10 < 0.05) y10 * 1e6 else y10 * 1000
		} else if (length(yraw) && grepl("N99", yraw[1])) {
			# RICEPRE_DS2014_101_FP.xls holds the un-evaluated formula "(((100-N99)/86)*((N97/650)*10000))/1000"
			w <- cnum(s1[r_yld - 1L, 14L])
			yld <- ((100 - mc[1]) / 86) * (w / area_ha)
		} else if (any(grepl("kg", yraw, ignore.case=TRUE))) {
			# whole-plot weight in kg at the reported moisture content (2014 DS ADN), on the
			# 750 m2 plot assumed above because these workbooks leave the field area blank
			w <- cnum(sub("[^0-9.]*$", "", grep("kg", yraw, ignore.case=TRUE, value=TRUE)[1]))
			yld <- ((100 - ifelse(is.na(mc[1]), 14, mc[1])) / 86) * (w / area_ha)
		} else if (any(ok) && sum(ok) == 1L && ynum[ok][1] > 20 && ynum[ok][1] < 1000 &&
				!is.na(area_ha) && abs(area_ha - 0.065) < 0.002) {
			# RICEPRE_DS2014_401_RP.xls (400 kg) and 402_PRI.xls (98 kg) on a 650 m2 plot
			yld <- ((100 - ifelse(is.na(mc[ok][1]), 14, mc[ok][1])) / 86) * (ynum[ok][1] / area_ha)
		} else if (any(ok) && any(ynum[ok] > 20)) {
			# the three cut weights in g per 10 m2 (= kg/ha) at the measured moisture content
			yld <- if (all(!is.na(mc[ok]))) mean(ynum[ok] * (100 - mc[ok]) / 86) else mean(ynum[ok])
		} else if (any(ok)) {
			# the three cuts in t/ha, already adjusted to 14% MC
			yld <- mean(ynum[ok]) * 1000
		}
		# only the unadjusted mean of cut weights without a moisture content is not at 14% MC
		yld_mc <- if (is.na(yld)) NA_real_ else if (any(ok) && any(ynum[ok] > 20) && is.na(y10) && !all(!is.na(mc[ok]))) NA_real_ else 14

		wide <- data.frame(
			station = station,
			treatment = trt,
			rep = as.integer(rep),
			plot_id = ifelse(!is.na(fld) & nzchar(fld), fld, ifelse(grepl("[1-4][0-9]{2}", fnb), sub(".*?([1-4][0-9]{2}).*", "\\1", fnb), NA_character_)),
			plot_area = round(area_ha * 10000, 1),
			latitude = lat,
			longitude = lon,
			geo_from_source = !is.na(lat) & !is.na(lon),
			# the previous crop field is also used for notes such as "fallow"
			previous_crop = ifelse(!is.na(prev) & grepl("rice", prev), prev, NA_character_),
			fallow_weeks = cnum(cval(s1, "Duration of fallow")),
			planting_method = if (cchk(s1, "Transplanted")) "transplanting" else if (cchk(s1, "Direct-seeded")) "direct seeding" else NA_character_,
			transplanting_days = cnum(cval(s1, "Age of seedlings")),
			plant_density = hills_sqm * 10000,
			# a few Form 1 sheets state the 20 x 20 cm transplanting spacing next to the method
			row_spacing = if (any(grepl("20\\s*cm\\s*x\\s*20\\s*cm", s1, ignore.case=TRUE))) 20 else NA_real_,
			plant_spacing = if (any(grepl("20\\s*cm\\s*x\\s*20\\s*cm", s1, ignore.case=TRUE))) 20 else NA_real_,
			planting_date = ced,
			harvest_date = cdate(cval(s1, "Harvest date")),
			variety = cvariety(cval(s1, "Rice variety", upto=11)),
			variety_type = if (cchk(s1, "Modern variety")) "modern" else if (cchk(s1, "Traditional variety")) "traditional" else if (cchk(s1, "Hybrid variety")) "hybrid" else NA_character_,
			OM_used = man > 0,
			OM_amount = man,
			fertilizer_used = if (!is.na(N_kg)) (N_kg > 0 || isTRUE(P_kg > 0) || isTRUE(K_kg > 0)) else if (fert_none) FALSE else if (!is.na(ftype)) TRUE else NA,
			fertilizer_type = ftype,
			# the number of splits is only known where the split rates themselves are filled in
			fertilizer_times = if (any(!is.na(cnum(spl$rate)))) length(unique(sub("^[NPK]", "", spl$label[!is.na(cnum(spl$rate))]))) else if (fert_none) 0L else NA_integer_,
			fertilizer_date = ifelse(nzchar(fdates), fdates, NA_character_),
			N_fertilizer = round(N_kg, 2),
			P_fertilizer = round(P_kg, 2),
			K_fertilizer = round(K_kg, 2),
			insecticide_used = if (!is.na(p_times[1])) p_times[1] > 0 else if (nzchar(p_prod[1])) TRUE else NA,
			insecticide_times = as.integer(p_times[1]),
			insecticide_product = ifelse(nzchar(p_prod[1]), p_prod[1], NA_character_),
			insecticide_dates = ifelse(nzchar(p_date[1]), p_date[1], NA_character_),
			herbicide_used = if (!is.na(p_times[2])) p_times[2] > 0 else if (nzchar(p_prod[2])) TRUE else NA,
			herbicide_times = as.integer(p_times[2]),
			herbicide_product = ifelse(nzchar(p_prod[2]), p_prod[2], NA_character_),
			herbicide_dates = ifelse(nzchar(p_date[2]), p_date[2], NA_character_),
			fungicide_used = if (!is.na(p_times[3])) p_times[3] > 0 else if (nzchar(p_prod[3])) TRUE else NA,
			fungicide_times = as.integer(p_times[3]),
			fungicide_product = ifelse(nzchar(p_prod[3]), p_prod[3], NA_character_),
			fungicide_dates = ifelse(nzchar(p_date[3]), p_date[3], NA_character_),
			molluscicide_used = if (!is.na(p_times[4])) p_times[4] > 0 else if (nzchar(p_prod[4])) TRUE else NA,
			molluscicide_times = as.integer(p_times[4]),
			molluscicide_product = ifelse(nzchar(p_prod[4]), p_prod[4], NA_character_),
			molluscicide_dates = ifelse(nzchar(p_date[4]), p_date[4], NA_character_),
			crop_health = if (cchk(s1, "Very good")) "very good" else if (cchk(s1, "^Good$")) "good" else if (cchk(s1, "Average")) "average" else if (cchk(s1, "^Poor$")) "poor" else if (cchk(s1, "Very poor")) "very poor" else NA_character_,
			lodging = cnum(cval(s1, "Lodging at last visit", upto=13)),
			yield = round(yld, 1),
			yield_moisture = yld_mc
		)

		## Form 2: one sheet per visit
		lv <- hc <- hi <- hp <- ha <- hw <- list()
		for (sh in grep("^form 2 visit", shs, ignore.case=TRUE, value=TRUE)) {
			s2 <- as.matrix(carobiner::read.excel(f, sheet=sh, col_names=FALSE, col_types="text"))
			if (nrow(s2) < 5L || ncol(s2) < 10L) next
			s2[is.na(s2)] <- ""
			s2 <- trimws(s2)
			nr2 <- nrow(s2); nc2 <- ncol(s2)
			rstr <- apply(s2, 1, paste, collapse=" ")
			# the 10 hill columns start at the column holding "1" in the "Hill or Quadrat No." header
			r_hill <- grep("Hill or", rstr, ignore.case=TRUE)
			if (!length(r_hill)) next
			c1 <- which(s2[r_hill[1], ] == "1")
			if (!length(c1) || c1[1] < 2L || c1[1] + 9L > nc2) next
			c1 <- c1[1]
			c_lbl <- c1 - 1L
			hcol <- c1:(c1 + 9L)
			acol <- c1:(c1 + 4L)

			vdate <- cdate(cval(s2[1, , drop=FALSE], "Date"))
			dv <- cright(s2, "development stage")
			dvs <- cnum(dv[nzchar(dv)][1])
			lbl <- tolower(s2[, c_lbl])
			# the crop growth labels are in column 1 of the 2011-2012 template and in the label
			# column of the 2013-2015 one, so they are located on the whole row
			cntr <- sapply(c("No\\. of tillers per hill", "No\\. of panicles per hill", "No\\. of leaves per tiller"),
				function(p) { i <- grep(p, rstr, ignore.case=TRUE); if (length(i)) i[1] else NA_integer_ })
			cnt <- t(sapply(cntr, function(i) if (is.na(i)) rep(NA_real_, 10) else cnum(s2[i, hcol])))
			if (is.na(vdate) && is.na(dvs) && all(is.na(cnt[1, ]))) next

			fid <- paste0(fn, "::", sh)
			lv[[sh]] <- data.frame(
				form_id = fid,
				date = vdate,
				visit = sub(".*Visit\\s*([1-4]b?).*", "\\1", sh, ignore.case=TRUE),
				DVS = as.integer(dvs),
				water_status = as.integer(cnum(cval(s2, "Water status")))
			)
			k <- !is.na(cnt[1, ]) | !is.na(cnt[2, ]) | !is.na(cnt[3, ])
			if (any(k)) hc[[sh]] <- data.frame(form_id=fid, hill=which(k),
				tillers_hill=cnt[1, k], panicles_hill=cnt[2, k], leaves_tiller=cnt[3, k])

			# the 5 sweep-net samples sit between the "Sweep No" header and the disease section
			swp <- grep("^sweep no", lbl)
			swp_rows <- if (length(swp)) {
				end <- grep("^Diseases$", s2[, 1L], ignore.case=TRUE)
				(swp[1] + 1L):(if (any(end > swp[1])) end[end > swp[1]][1] else min(nr2, swp[1] + 5L))
			} else integer()
			# number of hills assessed in each field area A-E, for the area injuries below it
			den_rows <- grep("^no\\. of hills or quadrats$", lbl)

			for (rr in (max(c(r_hill[1], cntr), na.rm=TRUE) + 1L):nr2) {
				i <- match(lbl[rr], inj_key$key)
				if (is.na(i)) next
				u <- if (rr %in% swp_rows) "sweep" else inj_key$unit[i]
				v <- cnum(s2[rr, if (u == "hill") hcol else acol])
				if (u == "fifty") {
					# the count out of 50 hills sits in a merged cell inside the hill columns
					v <- cnum(s2[rr, hcol])
					v <- v[!is.na(v)][1]
				}
				k <- !is.na(v)
				if (!any(k)) next
				if (inj_key$organ[i] == "insect") {
					hp[[length(hp) + 1L]] <- data.frame(form_id=fid,
						sweep = if (u == "sweep") which(k) else NA_integer_,
						hill = if (u == "sweep") NA_integer_ else which(k),
						pest_species = inj_key$pest_species[i],
						pest_incidence = as.integer(round(v[k])),
						organ = "insect")
				} else if (u == "hill") {
					hi[[length(hi) + 1L]] <- data.frame(form_id=fid, hill=which(k), injury_count=v[k],
						inj_key[i, c("injury", "organ", "pest_species", "disease")], row.names=NULL)
				} else {
					den <- if (u == "fifty") 50 else if (length(dr <- den_rows[den_rows < rr])) cnum(s2[tail(dr, 1), acol]) else rep(NA_real_, 5)
					ha[[length(ha) + 1L]] <- data.frame(form_id=fid,
						subarea = if (u == "fifty") "50 hills" else LETTERS[1:5][k],
						injury_count = v[k], denominator = den[if (u == "fifty") 1 else k][seq_len(sum(k))],
						inj_key[i, c("injury", "organ", "pest_species", "disease")], row.names=NULL)
				}
			}

			# weeds: cover ratings above and below the canopy and the ranks of the four weed
			# types in the three areas A, B and C (DP18 p. 11)
			ra <- grep("^above the rice canopy$", s2[, 1L], ignore.case=TRUE)
			rb <- grep("^below the rice canopy$", s2[, 1L], ignore.case=TRUE)
			if (length(ra) && length(rb)) {
				c_wt <- if (c1 == 5L) 10L else 11L
				wr <- matrix(NA_real_, 4, 3, dimnames=list(c("S", "BD", "G", "SD"), NULL))
				wsp <- character()
				for (r0 in ra[1]:min(nr2, ra[1] + 3L)) {
					wt <- sub("^SW$", "SD", toupper(s2[r0, min(c_wt, nc2)]))
					if (wt %in% rownames(wr) && nc2 >= c_wt + 3L) wr[wt, ] <- cnum(s2[r0, (c_wt + 1L):(c_wt + 3L)])
					if (nc2 >= c_wt + 5L) {
						sp <- s2[r0, (c_wt + 5L):nc2]
						wsp <- c(wsp, sp[nzchar(sp) & !grepl("^0$|^none$|^Main weed", sp, ignore.case=TRUE)])
					}
				}
				wa <- cnum(s2[ra[1], 3:5])
				wb <- cnum(s2[rb[1], 3:5])
				k <- !is.na(wa) | !is.na(wb) | apply(!is.na(wr), 2, any)
				if (any(k)) hw[[sh]] <- data.frame(form_id=fid, subarea=c("A", "B", "C")[k],
					weed_above_rating=wa[k], weed_below_rating=wb[k],
					weed_rank_sedge=wr["S", k], weed_rank_broadleaved=wr["BD", k],
					weed_rank_grass=wr["G", k], weed_rank_small=wr["SD", k],
					weed_species=if (length(wsp)) paste(unique(wsp), collapse="; ") else NA_character_)
			}
		}

		lvd <- if (length(lv)) do.call(rbind, lv) else NULL
		# 2012 DS Negros: the crop establishment date was entered as 2012-12-27 while Visit 1
		# is 2012-02-09 (ISSUES 6)
		v1 <- if (is.null(lvd)) NA_character_ else lvd$date[!is.na(lvd$date)][1]
		if (!is.na(ced) && !is.na(v1) && ced > v1 && substr(ced, 1, 4) == "2012" && substr(v1, 1, 4) == "2012") {
			ced <- sub("^2012", "2011", ced)
			wide$planting_date <- ced
		}
		# season and harvest year from the crop establishment date, or from Visit 1 (30-50 DAS)
		ref <- ifelse(is.na(ced), v1, ced)
		mo <- as.integer(substr(ref, 6, 7))
		yr <- as.integer(substr(ref, 1, 4)) + ifelse(!is.na(ced) & mo %in% c(11L, 12L), 1L, 0L)
		ssn <- if (is.na(ref)) NA_character_ else if (!is.na(ced)) ifelse(mo %in% c(11L, 12L, 1L, 2L, 3L), "dry", "wet") else ifelse(mo %in% 1:5, "dry", "wet")
		wide$season <- ssn
		wide$year <- yr
		if (is.na(wide$planting_date)) wide$planting_date <- as.character(yr)
		if (!is.null(lvd)) {
			# year typos in Form 2 visit dates (ISSUES 6): 2011 WS IRRI visits 3/4 entered as
			# 2010, 2014 DS PhilRice NE visits 2/3 as 2013, 2015 DS PhilRice ADN visit 2 as 2020
			bad <- c("IRRI_LB 2011 wet"="^2010-09-", "PhilRice_NE 2014 dry"="^2013-(03|04)-", "PhilRice_ADN 2015 dry"="^2020-04-")
			p <- bad[paste(station, yr, ssn)]
			if (!is.na(p)) {
				i <- !is.na(lvd$date) & grepl(p, lvd$date)
				lvd$date[i] <- sub("^[0-9]{4}", yr, lvd$date[i])
			}
			lvd$station <- station; lvd$season <- ssn; lvd$year <- yr
			lvd$treatment <- trt; lvd$rep <- as.integer(rep)
		}
		list(wide=wide, lv=lvd,
			hc=if (length(hc)) do.call(rbind, hc) else NULL,
			hi=if (length(hi)) do.call(rbind, hi) else NULL,
			hp=if (length(hp)) do.call(rbind, hp) else NULL,
			ha=if (length(ha)) do.call(rbind, ha) else NULL,
			hw=if (length(hw)) do.call(rbind, hw) else NULL)
	}

	xl <- lapply(fxl, parse_workbook)
	bindp <- function(x) do.call(rbind, Filter(Negate(is.null), lapply(xl, `[[`, x)))
	d_xl <- bindp("wide")
	lv_xl <- bindp("lv")
	hc_xl <- bindp("hc")
	hi_xl <- bindp("hi")
	hp_xl <- bindp("hp")
	ha_xl <- bindp("ha")
	hw_xl <- bindp("hw")

	## ---- d: visit level records of the ODK forms ----
	visitno <- c("1st"="1", "2nd"="2", "3rd"="3", "4th"="4")
	odk_visits <- function(r, id, station, season, year, researcher, treatment, rep, visit, date, dvs, ws, variety, method, status, lat, lon) {
		data.frame(form_id=id, researcher=researcher, station=station, season=season, year=as.integer(year),
			treatment=unname(trt_map[treatment]), rep=as.integer(rep), visit=unname(visitno[visit]),
			date=date, DVS=as.integer(dvs), growth_stage=unname(dvs_map[as.character(dvs)]),
			water_status=as.integer(ws), variety=cvariety(variety), planting_method=method,
			crop_health=cstatus(status), latitude=as.numeric(lat), longitude=as.numeric(lon))
	}
	# the 2014 WS and 2015 DS forms share one ODK form definition
	v12 <- do.call(rbind, Map(function(r, season, year) odk_visits(r, r$`_uuid`,
			r$`group_contact/station_name`, season, year, r$`group_contact/researcher_name`,
			r$`group_contact/treatment_name`, r$`group_contact/replicate_name`, r$`group_crop_info/visitNo_label`,
			substr(r$datetime, 1, 10), r$`group_crop_info/crop_stage`, r$`group_crop_info/water_status`,
			r$`group_crop_info/rice_variety`,
			c(transplanted="transplanting", direct_seeded="direct seeding")[tolower(trimws(r$`group_crop_info/planting_method`))],
			r$`crop_status/overall_cropstatus`, r$`_gps1_latitude`, r$`_gps1_longitude`),
		list(r1, r2), c("wet", "dry"), c(2014, 2015)))
	# one 2015 assessment date was entered as "10-Sep-04" (ISSUES 6)
	v3 <- odk_visits(r3, r3$KEY, r3$`GenInfo-station_name`, "wet", 2015, r3$`GenInfo-researcher_name`,
		r3$`GenInfo-treatment_name`, r3$`GenInfo-replicate_name`, r3$`GenInfo-visitNo_label`,
		as.character(as.Date(sub("^10-Sep-04$", "10-Sep-15", r3$`GenInfo-date_assessment`), "%d-%b-%y")),
		r3$`group_crop_info-crop_growth_stage`, NA, NA, NA, r3$`crop_status-overall_cropstatus`,
		r3$`barcode_number-gps1-Latitude`, r3$`barcode_number-gps1-Longitude`)
	# the Oct 2014 ODK workbook holds Visits 1 & 4 of PhilRice NE 2014 DS
	hl7 <- r7$`group_contact/Hill_label`
	v7 <- odk_visits(r7, r7$`_uuid`, "PhilRice_NE", "dry", 2014, r7$`group_contact/contact_person`,
		ifelse(grepl("Farmer", hl7, ignore.case=TRUE), "Farmer's practice",
			ifelse(grepl("Primitive", hl7, ignore.case=TRUE), "Primitive yield", "RICE-PRE")),
		sub(".*?([1-3])$", "\\1", trimws(hl7)), r7$`group_contact/visitNo_label`,
		substr(r7$datetime, 1, 10), r7$`group_crop_info/crop_stage`, r7$`group_crop_info/water_status`, NA,
		ifelse(tolower(r7$`group_crop_info/planting_method`) == "transplanted", "transplanting", NA_character_),
		NA, r7$`_gps1_latitude`, r7$`_gps1_longitude`)
	# the rat injury form is a separate visit to the same plots
	v4 <- data.frame(form_id=r4$KEY, station=r4$`barcode_number-station_name`, season="wet", year=2015L,
		treatment=unname(trt_map[r4$`barcode_number-treatment_name`]), rep=as.integer(r4$`barcode_number-replicate_name`),
		date=as.character(as.Date(r4$`barcode_number-date`, "%d-%b-%y")),
		DVS=as.integer(r4$`group_crop_info-crop_growth_stage`),
		latitude=r4$`gps1-Latitude`, longitude=r4$`gps1-Longitude`)

	# drop ODK training and test submissions (duplicates of real plot visits)
	vv <- carobiner::bindr(v12, v3, v7)
	vv <- vv[!grepl("^training|^test", vv$researcher, ignore.case=TRUE), ]
	vv$researcher <- NULL

	# crop cuts, IRRI 2015 WS (mean of 3 x 10 m2 cuts, adjusted to 14% moisture in the form)
	y5 <- data.frame(station=r5$`Geninfo-station_name`, season="wet", year=2015L,
		treatment=unname(trt_map[r5$`Geninfo-treatment_name`]), rep=as.integer(r5$`Geninfo-replicate_name`),
		plot_id=NA_character_, yield=round(r5$avecropcutyield * 1000, 1), yield_moisture=14,
		harvest_date=as.character(as.Date(r5$`Geninfo-datecropcut`, "%d-%b-%y")))
	# plot harvest, IRRI 2015 DS (mean of 3 samples per plot, adjusted to 14% moisture in the sheet)
	y6 <- data.frame(station="IRRI_LB", season="dry", year=2015L,
		treatment=unname(trt_map[r6$Treatment]), rep=as.integer(r6$Replicate),
		plot_id=as.character(r6$`Plot ID`), yield=round(r6$`T/HA` * 1000, 1), yield_moisture=14,
		# weighing date of all samples in sheet "RICE PRE harvest"
		harvest_date="2015-04-20")

	## ---- d: plot level records ----
	keys <- c("station", "season", "year", "treatment", "rep")
	# ODK plots of the seasons that have no Excel workbook (the PhilRice NE 2014 DS records
	# of v7 belong to plots that d_xl already holds)
	d_odk <- unique(rbind(vv[, keys], v4[, keys], y5[, keys], y6[, keys]))
	d_odk <- d_odk[!(do.call(paste, d_odk) %in% do.call(paste, d_xl[, keys])), , drop=FALSE]
	d_odk <- merge(d_odk, rbind(y5, y6)[, c(keys, "plot_id", "yield", "yield_moisture", "harvest_date")], by=keys, all.x=TRUE)
	# variety, planting method and crop status are recorded at each visit
	for (col in c("variety", "planting_method", "crop_health")) {
		s <- vv[!is.na(vv[[col]]), c(keys, col)]
		a <- aggregate(s[[col]], by=s[, keys], FUN=function(x) names(sort(table(x), decreasing=TRUE))[1])
		names(a)[ncol(a)] <- col
		d_odk <- merge(d_odk, a, by=keys, all.x=TRUE)
	}
	d_odk$planting_date <- as.character(d_odk$year)

	# GPS recorded by the ODK forms, averaged per station x season x year
	gps <- rbind(vv[, c("station", "season", "year", "latitude", "longitude")],
		v4[, c("station", "season", "year", "latitude", "longitude")])
	gps <- aggregate(cbind(latitude, longitude) ~ station + season + year, data=gps, FUN=mean)

	d <- carobiner::bindr(d_xl, d_odk)
	# fill the GPS of plots whose Form 1 has no coordinates (e.g. PhilRice NE 2014 DS)
	i <- match(paste(d$station, d$season, d$year), paste(gps$station, gps$season, gps$year))
	k <- is.na(d$latitude) & !is.na(i)
	d$latitude[k] <- gps$latitude[i[k]]
	d$longitude[k] <- gps$longitude[i[k]]
	d$geo_from_source[k] <- TRUE

	d <- merge(d, geo, by="station", all.x=TRUE)
	k <- is.na(d$latitude) | is.na(d$longitude)
	d$latitude[k] <- d$lat_fb[k]
	d$longitude[k] <- d$lon_fb[k]
	d$geo_from_source[k] <- FALSE
	d$geo_uncertainty <- ifelse(k, d$unc_fb, NA_real_)
	d$geo_source <- ifelse(k, d$src_fb, NA_character_)
	d$lat_fb <- d$lon_fb <- d$unc_fb <- d$src_fb <- NULL

	d$trial_id <- paste(d$station, d$year, d$season, sep="_")
	# "Field no." holds the plot code ("101", "101-FP", "103_RP") in the stations that use one,
	# and otherwise a label that only repeats station, treatment and replicate ("PHILRICE ADN_FP1")
	d$plot_id <- ifelse(grepl("^[1-4][0-9]{2}", d$plot_id), sub("^([1-4][0-9]{2}).*", "\\1", d$plot_id), NA_character_)
	d$country <- "Philippines"
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$crop_cut <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	# "RICE-PRE Generic Protocol.docx": Agroecology 3, irrigated rice (confirmed by the
	# "Irrigated" check box of Form 1, which is ticked in every workbook)
	d$irrigated <- TRUE
	d$stress <- "pests;disease;weeds"
	d <- d[order(d$trial_id, d$treatment, d$rep), ]
	rownames(d) <- NULL
	d$record_id <- seq_len(nrow(d))
	stopifnot(!anyDuplicated(d[, c("trial_id", "treatment", "rep")]))

	## ---- d: long table ----
	rid <- function(x) d$record_id[match(paste(x$station, x$year, x$season, x$treatment, x$rep),
		paste(d$station, d$year, d$season, d$treatment, d$rep))]
	lv_xl$record_id <- rid(lv_xl)
	vv$record_id <- rid(vv)
	v4$record_id <- rid(v4)
	lv_all <- carobiner::bindr(lv_xl[, c("form_id", "record_id", "date", "visit", "DVS", "water_status")],
		vv[, c("form_id", "record_id", "date", "visit", "DVS", "water_status")])
	# DVS is coded 10-100 and the water status 1-11; three values fall outside these scales
	# (DVS 202 in one visit, water status 90 in two) and are typing errors (ISSUES 12)
	lv_all$DVS[!lv_all$DVS %in% seq(10, 100, 10)] <- NA_integer_
	lv_all$water_status[!lv_all$water_status %in% 1:11] <- NA_integer_
	lv_all$growth_stage <- unname(dvs_map[as.character(lv_all$DVS)])
	# every long record carries the keys of the visit it was made in
	fv <- lv_all[, c("form_id", "record_id", "date", "visit", "DVS", "growth_stage")]

	# the ODK forms repeat the hill block for each of the 10 hills, with the hill number in
	# the group name and the variable name in the last part of the column name
	odk_hills <- function(r, id) {
		v <- grep("^group_[0-9]+[-/](group_number|group_pest|group_diseases|hill|group_others)", names(r), value=TRUE)
		v <- v[!grepl("note_", v)]
		data.frame(form_id=rep(id, length(v)),
			hill=rep(as.integer(sub("^group_([0-9]+).*", "\\1", v)), each=length(id)),
			var=rep(tolower(sub("^others[0-9]+_", "others_", sub("[0-9]+$", "", sub(".*[-/]", "", v)))), each=length(id)),
			value=trimws(as.character(unlist(r[v], use.names=FALSE))))
	}
	h <- rbind(odk_hills(r1, r1$`_uuid`), odk_hills(r2, r2$`_uuid`), odk_hills(r3, r3$KEY), odk_hills(r7, r7$`_uuid`))
	h <- h[!is.na(h$value) & nzchar(h$value) & h$form_id %in% vv$form_id, ]
	# typos in the Oct 2014 ODK column names, and a singular/plural variant in the 2014 WS form
	h$var <- sub("bacterialleaft", "bacterialleaf", sub("^pest_thrips$", "pest_thrip", h$var))

	hc_odk <- h[h$var %in% c("tiller_hill", "panicle_hill", "leaves_tiller"), ]
	hc_odk$value <- as.numeric(hc_odk$value)
	hc_odk <- reshape(hc_odk, idvar=c("form_id", "hill"), timevar="var", direction="wide")
	names(hc_odk) <- sub("^value\\.", "", names(hc_odk))
	names(hc_odk)[names(hc_odk) == "tiller_hill"] <- "tillers_hill"
	names(hc_odk)[names(hc_odk) == "panicle_hill"] <- "panicles_hill"

	# "other" injuries of the 2015 WS form: a free-text name and a count per plant part
	ho <- h[grepl("^others_(name|number)(panicle|leaves|tiller|injury)$", h$var), ]
	ho$part <- sub("^others_(name|number)", "", ho$var)
	ho$var <- sub("^others_(name|number).*", "\\1", ho$var)
	ho <- reshape(ho, idvar=c("form_id", "hill", "part"), timevar="var", direction="wide")
	ho <- data.frame(form_id=ho$form_id, hill=ho$hill, var=tolower(ho$value.name), value=ho$value.number)

	hi_odk <- merge(rbind(h[, names(ho)], ho), inj_key, by.x="var", by.y="key")
	hi_odk$injury_count <- as.numeric(hi_odk$value)
	hi_odk <- hi_odk[!is.na(hi_odk$injury_count) & hi_odk$unit == "hill", c("form_id", "hill", "injury_count", "injury", "organ", "pest_species", "disease")]

	# injury incidence = injured organs / organs present on the same hill
	hi_all <- merge(fv, carobiner::bindr(hi_xl, hi_odk), by="form_id")
	hi_all <- merge(hi_all, carobiner::bindr(hc_xl, hc_odk), by=c("form_id", "hill"), all.x=TRUE)
	den <- ifelse(hi_all$organ == "tiller", hi_all$tillers_hill,
		ifelse(hi_all$organ == "panicle", hi_all$panicles_hill, hi_all$tillers_hill * hi_all$leaves_tiller))
	inc <- round(100 * hi_all$injury_count / ifelse(den > 0, den, NA), 2)
	hi_all$disease_incidence <- ifelse(is.na(hi_all$disease), NA_character_, as.character(inc))
	hi_all$pest_injury_incidence <- ifelse(is.na(hi_all$disease), inc, NA_real_)
	hi_all[, c("tillers_hill", "panicles_hill", "leaves_tiller")] <- NULL

	# whole-area injuries of the ODK forms (areas A-E); the ODK forms do not record how many
	# hills were assessed, so these counts have no incidence
	odk_areas <- function(r, id) {
		v <- grep("[-/]area_[a-z]+[A-E]$", names(r), value=TRUE)
		data.frame(form_id=rep(id, length(v)), subarea=rep(sub(".*([A-E])$", "\\1", v), each=length(id)),
			var=rep(tolower(sub(".*area_([a-z]+)[A-E]$", "\\1", v)), each=length(id)),
			injury_count=suppressWarnings(as.numeric(unlist(r[v], use.names=FALSE))), denominator=NA_real_)
	}
	ha_odk <- rbind(odk_areas(r1, r1$`_uuid`), odk_areas(r2, r2$`_uuid`), odk_areas(r3, r3$KEY), odk_areas(r7, r7$`_uuid`))
	ha_odk <- merge(ha_odk[!is.na(ha_odk$injury_count) & ha_odk$form_id %in% vv$form_id, ], inj_key, by.x="var", by.y="key")
	ha_odk <- ha_odk[ha_odk$unit == "area", c("form_id", "subarea", "injury_count", "denominator", "injury", "organ", "pest_species", "disease")]
	ha_all <- merge(fv, carobiner::bindr(ha_xl, ha_odk), by="form_id")
	inc <- round(100 * ha_all$injury_count / ifelse(ha_all$denominator > 0, ha_all$denominator, NA), 2)
	ha_all$disease_incidence <- ifelse(is.na(ha_all$disease), NA_character_, as.character(inc))
	ha_all$pest_injury_incidence <- ifelse(is.na(ha_all$disease), inc, NA_real_)
	ha_all$denominator <- NULL

	# weeds by area
	odk_weeds <- function(r, id) {
		last <- sub(".*[-/]", "", names(r))
		v <- grep("^(weedabove_area|weedbelow_area|above_rice|below_rice|weed_broadleaved|broad_leaved|weed_grass|weed_sedge|weed_small|water_status|weeds_broadleaved|weeds_grass|weeds_sedge|weed_otherarea)[ABC]$", last)
		s <- grep("weed_listarea[ABC]/", names(r))
		vr <- sub("_?area$", "", sub("[ABC]$", "", last[v]))
		vr[vr == "above_rice"] <- "weedabove"
		vr[vr == "below_rice"] <- "weedbelow"
		vr[vr == "broad_leaved"] <- "weed_broadleaved"
		x <- data.frame(form_id=rep(id, length(v)),
			subarea=rep(sub(".*([ABC])$", "\\1", last[v]), each=length(id)),
			var=rep(vr, each=length(id)),
			value=trimws(as.character(unlist(r[v], use.names=FALSE))))
		if (length(s)) {
			# the "dirty dozen" weed species are check boxes, one column per species
			y <- data.frame(form_id=rep(id, length(s)),
				subarea=rep(sub(".*weed_listarea([ABC])/.*", "\\1", names(r)[s]), each=length(id)),
				var="weeds_list", value=rep(gsub("_", " ", sub(".*/", "", names(r)[s])), each=length(id)),
				present=as.logical(unlist(r[s], use.names=FALSE)))
			x <- rbind(x, y[y$present %in% TRUE, names(x)])
		}
		x[!is.na(x$value) & nzchar(x$value), ]
	}
	w3 <- odk_weeds(r3, r3$KEY)
	# the 2015 WS form stores the mid-point of the weed cover class (0, 5, 15, 45 and 80 %)
	# instead of the class itself; all other forms use the 0-4 classes of DP18 p. 11
	i <- w3$var %in% c("weedabove", "weedbelow")
	w3$value[i] <- as.character(match(as.numeric(w3$value[i]), c(0, 5, 15, 45, 80)) - 1L)
	w <- rbind(odk_weeds(r1, r1$`_uuid`), odk_weeds(r2, r2$`_uuid`), w3, odk_weeds(r7, r7$`_uuid`))
	w <- w[w$form_id %in% vv$form_id, ]
	# species typed into weed_otherarea*; "none" and its misspellings are placeholders
	spp <- w[w$var %in% c("weeds_broadleaved", "weeds_grass", "weeds_sedge", "weed_other", "weeds_list"), ]
	spp <- spp[!tolower(spp$value) %in% c("0", "o", "none", "non", "nene", "nome"), ]
	spp <- aggregate(value ~ form_id + subarea, data=spp,
		FUN=function(x) paste(unique(unlist(strsplit(x, " (?=[A-Z]{3})", perl=TRUE))), collapse="; "))
	names(spp)[3] <- "weed_species"
	wr <- w[w$var %in% c("weedabove", "weedbelow", "weed_broadleaved", "weed_grass", "weed_sedge", "weed_small", "water_status"), ]
	wr$value <- as.numeric(wr$value)
	wr <- reshape(wr, idvar=c("form_id", "subarea"), timevar="var", direction="wide")
	wn <- c(value.weedabove="weed_above_rating", value.weedbelow="weed_below_rating",
		value.weed_broadleaved="weed_rank_broadleaved", value.weed_grass="weed_rank_grass",
		value.weed_sedge="weed_rank_sedge", value.weed_small="weed_rank_small",
		value.water_status="water_status")
	i <- names(wr) %in% names(wn)
	names(wr)[i] <- wn[names(wr)[i]]
	hw_all <- merge(fv, carobiner::bindr(hw_xl, merge(wr, spp, by=c("form_id", "subarea"), all=TRUE)), by="form_id")

	# weed names: correct the spelling, write the names in full and use the accepted names. The species codes
	# (e.g. "LUDLI") are kept, because the source has no key
	weed_names <- c(
		"Altermanthera sessilis" = "Alternanthera sessilis", "Ammania multiflora" = "Ammannia multiflora", "paragrass" = "Brachiaria mutica",
		"C. difformis" = "Cyperus difformis", "C.difformis" = "Cyperus difformis", "C. irai" = "Cyperus iria", "C. iria" = "Cyperus iria",
		"Cyperus iria L." = "Cyperus iria", "c. iria" = "Cyperus iria", "cyperus iria" = "Cyperus iria", "cyprus iria" = "Cyperus iria",
		"C. rotundus" = "Cyperus rotundus", "Cyperus" = "Cyperus sp.", "Cyperus sp" = "Cyperus sp.", "Cyperus spp" = "Cyperus sp.",
		"Cyperus spp." = "Cyperus sp.", "cyperus spp." = "Cyperus sp.", "D. aegptium" = "Dactyloctenium aegyptium",
		"D. ciliaris" = "Digitaria ciliaris", "D. cilliaris" = "Digitaria ciliaris", "E. coloan" = "Echinochloa colona",
		"E. colona" = "Echinochloa colona", "E.colona" = "Echinochloa colona", "Echinoclea colona" = "Echinochloa colona",
		"Echinocloa colona" = "Echinochloa colona", "E. cruas galli" = "Echinochloa crus-galli", "E. cruas-galli" = "Echinochloa crus-galli",
		"E. crugalli" = "Echinochloa crus-galli", "E. crus galli" = "Echinochloa crus-galli", "E. crus-galli" = "Echinochloa crus-galli",
		"E. crusgalli" = "Echinochloa crus-galli", "E. crusgallli" = "Echinochloa crus-galli", "E.crus-galli" = "Echinochloa crus-galli",
		"E.crusgalli" = "Echinochloa crus-galli", "Echenochloa crusgalli" = "Echinochloa crus-galli",
		"Echenocloa crusgali" = "Echinochloa crus-galli", "Echenocloa crusgalli" = "Echinochloa crus-galli",
		"Echinichloa crusgalli" = "Echinochloa crus-galli", "Echinochloa crus galli" = "Echinochloa crus-galli",
		"Echinochloa crusgalli" = "Echinochloa crus-galli", "Echinocla  crusgalli" = "Echinochloa crus-galli",
		"Echinocloa crusgalli" = "Echinochloa crus-galli", "echinocloa crus-galli" = "Echinochloa crus-galli",
		"echinocloa cruss -galli" = "Echinochloa crus-galli", "E glab" = "Echinochloa glabrescens", "E. glabrescence" = "Echinochloa glabrescens",
		"E. glabrescens" = "Echinochloa glabrescens", "E. grlabrescens" = "Echinochloa glabrescens", "E.glabrescens" = "Echinochloa glabrescens",
		"Echicnochloa glabrescens" = "Echinochloa glabrescens", "Echinocloa glabrescens" = "Echinochloa glabrescens",
		"Echenocloa sp" = "Echinochloa sp.", "Echenocloa sp." = "Echinochloa sp.", "Echinochloa sp" = "Echinochloa sp.",
		"Echinochloa spp." = "Echinochloa sp.", "Echinocloa sp" = "Echinochloa sp.", "Echinocloa sp." = "Echinochloa sp.",
		"Echinocloa spp." = "Echinochloa sp.", "Eclipta prostata" = "Eclipta prostrata", "F. miliacea" = "Fimbristylis miliacea",
		"F. milicea" = "Fimbristylis miliacea", "F. milliacea" = "Fimbristylis miliacea", "F.miliacea" = "Fimbristylis miliacea",
		"Fimbristylid miliacea" = "Fimbristylis miliacea", "Fimbristylis maliacae" = "Fimbristylis miliacea",
		"Fimbristylis maliacea" = "Fimbristylis miliacea", "Fimbristylis meliacea" = "Fimbristylis miliacea",
		"Fimbristylis mileacea" = "Fimbristylis miliacea", "Fimbristylis milliacea" = "Fimbristylis miliacea",
		"Fimbristyllis miliacea" = "Fimbristylis miliacea", "Fimbristyllis milliacea" = "Fimbristylis miliacea",
		"Fimmbristyllis milliacea" = "Fimbristylis miliacea", "fimbristylis miliacea" = "Fimbristylis miliacea",
		"fimbrystylis milliaceae" = "Fimbristylis miliacea", "Fimbristylis" = "Fimbristylis sp.", "Fimbristylis sp" = "Fimbristylis sp.",
		"Fimbristylis spp." = "Fimbristylis sp.", "Fimbristyllis spp" = "Fimbristylis sp.", "Fimbristysp." = "Fimbristylis sp.",
		"Fimbristyylis sp" = "Fimbristylis sp.", "Hydrolea" = "Hydrolea sp.", "Hydrolia" = "Hydrolea sp.", "Hyrdrolea" = "Hydrolea sp.",
		"H. zeylanica" = "Hydrolea zeylanica", "H.zeylanica" = "Hydrolea zeylanica", "Hydroela zeylanica" = "Hydrolea zeylanica",
		"Hydrolea seylanica" = "Hydrolea zeylanica", "Hydrolea zylanica" = "Hydrolea zeylanica", "Hydrolia zeylanica" = "Hydrolea zeylanica",
		"Hydrolla zeylanica" = "Hydrolea zeylanica", "hydrolea zeylanica" = "Hydrolea zeylanica", "I. aquatica" = "Ipomoea aquatica",
		"Kangkong (Ipomea aquatica)" = "Ipomoea aquatica", "kangkong" = "Ipomoea aquatica", "Ipomea sp." = "Ipomoea sp.",
		"I. rogosum" = "Ischaemum rugosum", "I. rogusum" = "Ischaemum rugosum", "I. roguzum" = "Ischaemum rugosum",
		"I. rugosum" = "Ischaemum rugosum", "I. rugozum" = "Ischaemum rugosum", "I.rugosum" = "Ischaemum rugosum",
		"Iscahemum rogusom" = "Ischaemum rugosum", "Ischaemum rogusom" = "Ischaemum rugosum", "Ischaemum ruygosum" = "Ischaemum rugosum",
		"Ischamum rugosum" = "Ischaemum rugosum", "Ischeamum rogusom" = "Ischaemum rugosum", "L chinensis" = "Leptochloa chinensis",
		"L. chinensis" = "Leptochloa chinensis", "L.chinensis" = "Leptochloa chinensis", "Lepthochoa chinensis" = "Leptochloa chinensis",
		"Leptochoa chinensis" = "Leptochloa chinensis", "leptochloa chinensis" = "Leptochloa chinensis", "Lepthochloa sp." = "Leptochloa sp.",
		"Leptochloa" = "Leptochloa sp.", "Leptopchloa" = "Leptochloa sp.", "L adscendens" = "Ludwigia adscendens",
		"L. adscendens" = "Ludwigia adscendens", "Ludwidgia adscedence" = "Ludwigia adscendens", "ludwigia adscendens" = "Ludwigia adscendens",
		"L. hyssopifilia" = "Ludwigia hyssopifolia", "L. hyssopifolia" = "Ludwigia hyssopifolia", "L octovalvis" = "Ludwigia octovalvis",
		"L. octavalvis" = "Ludwigia octovalvis", "L. octovalbis" = "Ludwigia octovalvis", "L. octovalvis" = "Ludwigia octovalvis",
		"L.octovalvis" = "Ludwigia octovalvis", "Ludwigia Octovalvis" = "Ludwigia octovalvis", "L perennis" = "Ludwigia perennis",
		"L perrenis" = "Ludwigia perennis", "Lidwigia sp." = "Ludwigia sp.", "Ludwidgia sp." = "Ludwigia sp.", "Ludwigia" = "Ludwigia sp.",
		"Ludwigia sp" = "Ludwigia sp.", "Ludwigia sp.." = "Ludwigia sp.", "Ludwigia spp." = "Ludwigia sp.", "Ludwigiasp" = "Ludwigia sp.",
		"ludwgigia spp." = "Ludwigia sp.", "ludwigia spp." = "Ludwigia sp.", "M. vaginalis" = "Monochoria vaginalis",
		"M.vaginalis" = "Monochoria vaginalis", "P. Distium" = "Paspalum distichum", "Pesti stratiotes" = "Pistia stratiotes",
		"Pestia stratiotes" = "Pistia stratiotes", "Sesbania" = "Sesbania sp.", "Spenoclea" = "Sphenoclea sp.", "Sphenochlea" = "Sphenoclea sp.",
		"Sphenochlea sp." = "Sphenoclea sp.", "Sphenochloa sp." = "Sphenoclea sp.", "Sphenoclea" = "Sphenoclea sp.",
		"Sphenoclea sp" = "Sphenoclea sp.", ".S.zeylanica" = "Sphenoclea zeylanica", "S. ceylanica" = "Sphenoclea zeylanica",
		"S. zeylanica" = "Sphenoclea zeylanica", "S.zeylanica" = "Sphenoclea zeylanica", "Shenoclea zeylanica" = "Sphenoclea zeylanica",
		"Spenochloa zeylanica" = "Sphenoclea zeylanica", "Sphenochlea zeylanica" = "Sphenoclea zeylanica",
		"Sphenochloa zeylanica" = "Sphenoclea zeylanica", "Sphenoclea zyalanica" = "Sphenoclea zeylanica",
		"Sphenoclea zylanica" = "Sphenoclea zeylanica", "Sphrnoclea zeylanica" = "Sphenoclea zeylanica",
		"sphenoclea zeylanica" = "Sphenoclea zeylanica", "Weedy rice" = "weedy rice", "offtypes (weedy rice)" = "weedy rice",
		"offtypes/weedy rice" = "weedy rice", "weedy rice/offtypes" = "weedy rice", "weedy rice/offtypes (6%)" = "weedy rice"
	)
	weed_lists <- c(
		"cyperus spp. Hydrolea zeylanica" = "Cyperus sp.;Hydrolea zeylanica", "L. hyssopifolia, ladybird beetle" = "Ludwigia hyssopifolia",
		"Ludwigia sp. Sphenoclea sp." = "Ludwigia sp.;Sphenoclea sp.",
		"Sphenoclea zeylanica Fimbristylis sp." = "Sphenoclea zeylanica;Fimbristylis sp."
	)
	fix_weeds <- function(x) {
		x <- trimws(unlist(strsplit(x, ";")))
		i <- x %in% names(weed_lists)
		x[i] <- weed_lists[x[i]]
		i <- x != "grasshopper, fly, wasp"
		x <- c(x[!i], trimws(unlist(strsplit(x[i], "[;,]"))))
		x <- x[nzchar(x)]
		i <- x %in% names(weed_names)
		x[i] <- weed_names[x[i]]
		paste(unique(x), collapse="; ")
	}
	i <- !is.na(hw_all$weed_species)
	hw_all$weed_species[i] <- sapply(hw_all$weed_species[i], fix_weeds)

	# insect counts, by hill (tapping or direct count) or by sweep-net sample; only the Excel
	# Form 2 counts insects, the ODK forms record injuries only
	hp_all <- merge(fv, hp_xl, by="form_id")

	# rat injury form: injured and total tillers at 8 sampling points in each of 3 strata
	rv <- grep("^stratum_[0-9]-sp[0-9]_[0-9]?(total|injured)$", names(r4), value=TRUE)
	rt <- data.frame(form_id=rep(r4$KEY, length(rv)),
		stratum=rep(as.integer(sub("^stratum_([0-9]).*", "\\1", rv)), each=nrow(r4)),
		point=rep(as.integer(sub("^stratum_[0-9]-sp([0-9]).*", "\\1", rv)), each=nrow(r4)),
		var=rep(sub(".*(total|injured)$", "\\1", rv), each=nrow(r4)),
		value=unlist(r4[rv], use.names=FALSE))
	rt <- reshape(rt, idvar=c("form_id", "stratum", "point"), timevar="var", direction="wide")
	rt <- data.frame(form_id=rt$form_id, stratum=rt$stratum, point=rt$point,
		tillers_point=rt$value.total, injury_count=rt$value.injured,
		pest_injury_incidence=round(100 * rt$value.injured / rt$value.total, 2),
		injury="rat injury", pest_species="rats", organ="tiller")
	rt <- merge(rt, data.frame(form_id=v4$form_id, record_id=v4$record_id, date=v4$date, DVS=v4$DVS,
		growth_stage=unname(dvs_map[as.character(v4$DVS)])), by="form_id")

	long <- carobiner::bindr(lv_all, hi_all, ha_all, hw_all, hp_all, rt,
		merge(fv, carobiner::bindr(hc_xl, hc_odk), by="form_id"))
	long$form_id <- NULL
	# days after planting of each assessment
	pd <- d$planting_date[match(long$record_id, d$record_id)]
	pd[!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", pd)] <- NA_character_
	long$DAP <- as.integer(as.Date(long$date) - as.Date(pd))
	long$DAP[!is.na(long$DAP) & long$DAP < 0] <- NA_integer_

	d$station <- NULL
	d$year <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
