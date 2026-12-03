#!python
# Mash up a set of save files, run as apply command
import os
import io
import subprocess 
import pandas

cultivars = ["CBA_Captain", "PBA_Drummond", "PBA_HatTrick", "PBA_Striker"]


grpP = subprocess.run(
    args = ["/usr/bin/grep", "\\*\\*\\*" , "9 Yield.par" ],
    capture_output=True, text=True)
csvString = grpP.stdout.replace("***,", "")
df = pandas.read_csv(io.StringIO(csvString))
defaultPars = df.groupby(['Cultivar'])['Command'].apply(list).to_dict()

lines = []

# Load base apsimx
lines.append(f'load {os.getwd()}/{apsimFileName}')

# Build command list
for cultivar_name in cultivars:
    lines.append(f"add new Cultivar to [Replacements].Cultivars name {cultivar_name}")
    lines.append(f'[Replacements].Cultivars.{cultivar_name}.Command = ')
    for line in defaultPars[cultivar_name]:
        lines.append(f'[Replacements].Cultivars.{cultivar_name}.Command += {line}')

# Save and run
#lines.append(f"save {os.path.join(runSpec['simulationPath'], runSpec['apsimFileName'])}")
lines.append("run")
#tmpApsimFileName = runSpec['apsimFileName'].replace(".apsimx", ".tmp.apsimx")
#lines.append(f"delete {cultivar_name}")
    
Path(os.path.join(runSpec['simulationPath'], runSpec['apply_path'])).write_text("\n".join(lines))
