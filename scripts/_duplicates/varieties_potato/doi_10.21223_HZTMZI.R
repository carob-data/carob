# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Exact duplicate subset of doi:10.21223/PNCHJP: both files
# (01_PTAbiotic stress112018_Majes_VHW_Cycle 7.xlsx, md5 cad60fa8f23a244530d24e28c67255cf;
#  02_LTVR_LM_2020_VHW_Cycle 7.xlsx, md5 d0f6ed8a5947f859a3df147f0db3ae67)
# are byte-for-byte identical to the corresponding files in doi:10.21223/PNCHJP
# (which also includes 01_LTVR_Majes_2022_Cycle 7.xlsx).

carob_script <- function(path) {

"
Dataset for: Asian table potato early maturing. Preliminary trials

Evaluation of abiotic stress tolerance in advance potatoes clones of the lowland tropic virus resistant population (LTVR - Cycle 7) under heat conditions in 2018 and 2020.
"

	uri <- "doi:10.21223/HZTMZI"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)
}
