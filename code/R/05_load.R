# Step 5. Data of the paper: the aggregate bundle of the engine (list A, 68 objects) with the engine labels turned into English (R/01_bundle.R),
# the 13 objects that the bundle on disk lacks (R/02_rebuilt_objects.R), and Tables G.2 and G.3 counted again from the raw hospital rows
# (R/03_recount_g2_g3.R). Reads maternal_jkn_aggregates.rds, data/frozen/ and data/hospital_claims.rds; writes nothing.
source("R/01_bundle.R")                          # list A, the patient table pt, English labels (en_lab)
source("R/02_rebuilt_objects.R")                 # 3 objects rebuilt from the bundle, 10 frozen from the published tables
source("R/03_recount_g2_g3.R")                   # Tables G.2 and G.3 and Figure G.4 from the raw hospital rows, when data/hospital_claims.rds exists
N_OBJ <- length(A)
