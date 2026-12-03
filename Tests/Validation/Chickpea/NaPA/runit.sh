#!/bin/bash

#python -u 1\ emergence.py  2>&1 |tee 1\ emergence.par
#python -u 2\ Budding.py  2>&1 |tee 2\ Budding.par
python -u 3\ Flowering.py  2>&1 |tee 3\ Flowering.par
python -u 4\ Podding.py  2>&1 |tee 4\ Podding.par
python -u 5\ Maturity.py  2>&1 |tee 5\ Maturity.par
python -u 6e\ LAI.py 2>&1 |tee 6e\ LAI.par
python -u 6f\ LAI.py 2>&1 |tee 6f\ LAI.par

