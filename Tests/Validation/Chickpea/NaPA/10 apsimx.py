#!python
# Mash up a set of save files, run as apply command
import os
import io
import subprocess 
import pandas
import pathlib
HOME = os.getenv("HOME")
APSIM_EXE = f"{HOME}/src/ApsimXNaPA/bin/Debug/net10.0/Models"

# Lines with *** are csv for us. The rest is (random) diagnostics
grpP = subprocess.run(
    args = ["/usr/bin/grep", "\\*\\*\\*" , "7h LAI.par" ],
    capture_output=True, text=True)
csvString = grpP.stdout.replace("***,", "")
df = pandas.read_csv(io.StringIO(csvString))
defaultPars = df.groupby(['Cultivar'])['Command'].apply(list).to_dict()

lines = []

# Load base apsimx
lines.append(f'load {os.getcwd()}/NaPA.apsimx')

lines.append(f'delete all [Replacements].Chickpea')
lines.append(f'add [Chickpea] from Chickpea.json to [Replacements]')
lines.append(f"delete all [Replacements].Cultivars")
lines.append(f"add new Folder to [Replacements] name Cultivars")

# Build command list
for cultivar_name in defaultPars.keys():
    lines.append(f'delete [Replacements].Chickpea.Cultivars.{cultivar_name}')
    lines.append(f"add new Cultivar to [Replacements].Chickpea.Cultivars name {cultivar_name}")
    lines.append(f'[Replacements].Chickpea.Cultivars.{cultivar_name}.Command = ')
    for line in defaultPars[cultivar_name]:
        lines.append(f'[Replacements].Chickpea.Cultivars.{cultivar_name}.Command += {line}')


lines.append(f'save {os.getcwd()}/NaPA-all.apsimx')

#lines.append("run")
    
pathlib.Path("NaPA.applyAll.txt").write_text("\n".join(lines))
subprocess.run(
        [ APSIM_EXE, "--apply", "NaPA.applyAll.txt" ],
        text=True)


