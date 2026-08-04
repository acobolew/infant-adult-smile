#!/bin/zsh
autoload -Uz zmv

zmv 'data/local_data/PyAFAR/(*)/(*)Wieteke(*)' 'data/local_data/PyAFAR/${1}/${2}P2${3}'
zmv 'data/local_data/PyAFAR/(*)/(*)Laura(*)' 'data/local_data/PyAFAR/${1}/${2}P3${3}'
zmv 'data/local_data/PyAFAR/(*)/(*)Sari(*)' 'data/local_data/PyAFAR/${1}/${2}P4${3}'
zmv 'data/local_data/PyAFAR/(*)/(*)Linnea(*)' 'data/local_data/PyAFAR/${1}/${2}P5${3}'
git add .
git ls-files -z --deleted | xargs -0 git rm
