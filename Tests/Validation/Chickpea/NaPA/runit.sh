#!/bin/bash

#python -u 1\ emergence.py  2>&1 |tee 1\ emergence.par
#python -u 2\ Budding.py  2>&1 |tee 2\ Budding.par
python -u 3a\ Flowering.py  2>&1 |tee 3a\ Flowering.par
python -u 3b\ Flowering.py  2>&1 |tee 3b\ Flowering.par
python -u 4a\ Podding.py  2>&1 |tee 4a\ Podding.par
python -u 4b\ Podding.py  2>&1 |tee 4b\ Podding.par
python -u 5\ Maturity.py  2>&1 |tee 5\ Maturity.par
python -u 6\ NodeNumber.py 2>&1 |tee 6\ NodeNumber.par
python -u 7g\ LAI.py 2>&1 |tee 7g\ LAI.par
python -u 7h\ LAI.py 2>&1 |tee 7h\ LAI.par
# 8 BranchNumber
# 9 Yield

#Mash up 7h.par here
#${HOME}/src/ApsimXNaPA/bin/Debug/net10.0/Models --apply NaPA-all.apply.txt
#${HOME}/src/ApsimXNaPA/bin/Debug/net10.0/Models --apply Chickpea.json.apply.txt
