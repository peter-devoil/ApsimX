import datetime as dt
import pandas as pd
import numpy as np 
import matplotlib.pyplot as plt
import matplotlib.dates as mdates
import subprocess 
import sqlite3
import scipy.optimize 
from skopt import gp_minimize
from skopt.callbacks import CheckpointSaver
from skopt import load
from skopt.plots import plot_convergence
from skopt.plots import plot_objective
from skopt.space import Real
from skopt.space import Space
from skopt import Optimizer
from skopt.utils import create_result
import matplotlib.gridspec as gridspec
from matplotlib.pyplot import savefig
import os
import io

from pathlib import Path

plt.ioff()

# Gather the previously derived parameters parameters into a dict     
#grpP = subprocess.run(
#    args = ["/usr/bin/grep", "\\*\\*\\*" , "5 Maturity.par" ],
#    capture_output=True, text=True)
#csvString = grpP.stdout.replace("***,", "")
#df = pd.read_csv(io.StringIO(csvString))
#defaultPars = df.groupby(['Cultivar'])['Command'].apply(list).to_dict()
defaultPars = {}

# ggplot(observedPartitioning) + geom_point(aes(x=Chickpea.Leaf.NodeNumber, y= Chickpea.Leaf.BranchNumber))
#'[Chickpea].Leaf.BranchNumber.CumulativeBranching.DeltaBranch.BranchingRate.XYPairs.X = 0, 10, 37, 50"
#'                                                                               YTot = 0, 4, 6, 20"
#[Chickpea].Leaf.BranchNumber.CumulativeBranching.DeltaBranch.BranchingRate.XYPairs.Y = 0, 0.4, 0.074, 1.077"

paramNames = [
    "Temp_X1", "Temp_dX2", "Temp_Y2",
    "Water_X1", "Water_dX2", "Water_Y2",
    "Cover_X1", "Cover_dX2", "Cover_Y2"
]



#x = 0, x1, x2, 1
#y = 0, 0, 1, 1

space_dims = [
        Real(15.0, 40.0, name=paramNames[0]), 
        Real(0.0, 25.0, name=paramNames[1]),
        Real(0.0, 1.0, name=paramNames[2]),
        
        Real(0.0, 1.0, name=paramNames[0]),
        Real(0.0, 1.0, name=paramNames[1]), 
        Real(0.0, 1.0, name=paramNames[2]), 
        
        Real(0.0, 1.0, name=paramNames[0]),
        Real(0.0, 1.0, name=paramNames[1]),
        Real(0.0, 1.0, name=paramNames[2]) 
]
space = Space(space_dims)

# Expert guess (must be list of lists)
expert_guesses = [[ 30, 5, 0.1, 
                    0.3, 0.3, 0.9,
                    0.3, 0.2, 0.8
                   ]]

    # Fitting options

CultivarToFit = ["PBA_Drummond", "CBA_Captain", "PBA_HatTrick", "PBA_Striker"]
ObsPredTableName = "ObsPred"
random_sample_size = 5
stage_size = 2#8
max_stages = 2#10

HOME = os.getenv("HOME")
FITTING_VARIABLES = ['Chickpea.Leaf.BranchNumber'] #[Chickpea].AboveGround.Wt
APSIM_EXE = f"{HOME}/src/ApsimXNaPA/bin/Debug/net8.0/Models"

def write_cultivar_apply_file(runSpec: dict, parameters: dict):
    """
    Write an APSIM apply file to select a cultivar and override its parameters.

    parameters: dict mapping APSIM variable paths to values, e.g.
        {
            "[Phenology].JuvenileBase.FixedValue": 30,
            "[Phenology].VernSensitivity.FixedValue": 0.22,
        }
    """

    lines = []
    

    # Load base apsimx
    lines.append(f"load {os.path.join(runSpec['simulationPath'], runSpec['apsimFileName'])}")
    lines.append(f"[DataStore].ObsPred.PredictedTableName = DailyReport")
    lines.append(f"[DataStore].ObsPred.FieldName2UsedForMatch = Clock.Today")

    #for cultivar_name in runSpec["cultivarNames"]:
    #    # Build command list
    #    lines.append(f"add new Cultivar to Replacements name {cultivar_name}")
    #for line in defaultPars[cultivar_name]:
    #    lines.append(f'[Replacements].{cultivar_name}.Command += {line}')
    for cultivar_name in runSpec["cultivarNames"]:
        lines.append(f"add {cultivar_name} to Replacements")
        #for key, value in parameters.items():
        #    lines.append(f'[Replacements].{cultivar_name}.Command += {variable_paths[key]} = {value}')

        x1 = parameters['Temp_X1']
        x2 = max(parameters['Temp_X1'], 
                 min(40.0, parameters['Temp_X1'] + parameters['Temp_dX2']))
        y2 = parameters['Temp_Y2']
        lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.BranchNumber.CumulativeBranching.DeltaBranch.TemperatureFactor.XYPairs.X =   {str(x1)}, {str(x2)}"), 
        lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.BranchNumber.CumulativeBranching.DeltaBranch.TemperatureFactor.XYPairs.Y =   1,         {str(y2)}"), 

        x1 = parameters['Water_X1']
        x2 = max(parameters['Water_X1'], 
                     min(1.0, parameters['Water_X1'] + parameters['Water_dX2']))
        y1 = parameters['Water_Y2']
        lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.BranchNumber.CumulativeBranching.DeltaBranch.WaterFactor.XYPairs.X =  {str(x1)}, {str(x2)}"), 
        lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.BranchNumber.CumulativeBranching.DeltaBranch.WaterFactor.XYPairs.Y =  {str(y1)}, 1"), 

        x1 = parameters['Cover_X1']
        x2 = max(parameters['Cover_X1'], 
                 min(1.0, parameters['Cover_X1'] + parameters['Cover_dX2']))
        y2 = parameters['Cover_Y2']
        lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.BranchNumber.CumulativeBranching.DeltaBranch.CoverFactor.XYPairs.X =  {str(x1)}, {str(x2)}"), 
        lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.BranchNumber.CumulativeBranching.DeltaBranch.CoverFactor.XYPairs.Y =  1,         {str(y2)}"), 
        #lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.AreaOfLargest.FixedValue = 0.000642")
        #lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.NodeNumber.PostEmergenceNodes.DeltaNode.WaterFactor.XYPairs.X =  0, 0.1, 0.7, 1"), 
        #lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.NodeNumber.PostEmergenceNodes.DeltaNode.WaterFactor.XYPairs.Y =  0, 0,   0.9, 1")
        # slope = 4:
        lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.BranchNumber.CumulativeBranching.DeltaBranch.BranchingRate.XYPairs.X = 0, 50")
        lines.append(f"[Replacements].{cultivar_name}.Command += [Chickpea].Leaf.BranchNumber.CumulativeBranching.DeltaBranch.BranchingRate.XYPairs.Y = 4, 4")
    # Save and run
    lines.append("run")
    #tmpApsimFileName = runSpec['apsimFileName'].replace(".apsimx", ".tmp.apsimx")
    #lines.append(f"save {os.path.join(runSpec['simulationPath'], tmpApsimFileName)}")
    #lines.append(f"delete {cultivar_name}")
    
    Path(os.path.join(runSpec['simulationPath'], runSpec['apply_path'])).write_text("\n".join(lines))
    
# # Calculate loss 
# Take results from simulation run and calculate a loss value using NSE

def calcLoss(fitting_variables, obs_pred):
    """
    Calculate loss using NSE with:
    - Strict validation (fatal on structural issues)
    - Smooth squashing for poor NSE
    - Full resolution for good NSE
    """

    sc_obs = []
    sc_pred = []
    raw_obs = []
    raw_pred = []

    # -------------------------
    # Extract and scale data
    # -------------------------
    for var in fitting_variables:
        obs_col = f"Observed.{var}"
        pred_col = f"Predicted.{var}"

        if obs_col not in obs_pred:
            raise RuntimeError(
                f"Missing required observed columns: {obs_col}"
            )
        if pred_col not in obs_pred:
            raise RuntimeError(
                f"Missing required predicted columns: {pred_col}"
            )

        df = obs_pred[[obs_col, pred_col]].dropna()

        if df.empty:
            raise RuntimeError(
                f"No valid data for variable '{var}' after dropping NaNs"
            )

        # Ensure numeric
        df[obs_col] = pd.to_numeric(df[obs_col], errors="coerce")
        df[pred_col] = pd.to_numeric(df[pred_col], errors="coerce")

        df = df.dropna()

        if df.empty:
            raise RuntimeError(
                f"No valid numeric data for variable '{var}'"
            )

        v_max = df[obs_col].max()
        v_min = df[obs_col].min()

        # -------------------------
        # Scaling safety (should not happen now)
        # -------------------------
        if v_max == v_min:
            raise RuntimeError(
                f"Zero variation in observations for '{var}'. "
                "This indicates a data or simulation issue."
            )

        # Scale to 0–1
        obs_scaled = (df[obs_col] - v_min) / (v_max - v_min)
        pred_scaled = (df[pred_col] - v_min) / (v_max - v_min)

        sc_obs.append(obs_scaled.values)
        sc_pred.append(pred_scaled.values)
        raw_obs.append(df[obs_col].values)
        raw_pred.append(df[pred_col].values)

    # -------------------------
    # Final concatenation
    # -------------------------
    if not sc_obs:
        raise RuntimeError(
            "No valid observation/prediction data found across all variables."
        )

    sc_obs = np.concatenate(sc_obs)
    sc_pred = np.concatenate(sc_pred)
    raw_obs = np.concatenate(raw_obs)
    raw_pred = np.concatenate(raw_pred)

    # -------------------------
    # NSE calculation
    # -------------------------
    obs_mean = np.mean(sc_obs)
    denominator = np.sum((sc_obs - obs_mean) ** 2)

    if denominator == 0:
        raise RuntimeError(
            "Zero variance in observations (NSE undefined). "
            "Check simulation outputs."
        )

    nse = 1.0 - np.sum((sc_obs - sc_pred) ** 2) / denominator

    # -------------------------
    # LOSS TRANSFORMATION
    # -------------------------
    # Keep full resolution for good fits
    if nse >= 0:
        loss = -nse
    else:
        # Smooth squash for poor fits (no hard cap)
        loss = np.tanh(-nse)

    return loss, len(sc_obs), sc_obs, sc_pred, raw_obs, raw_pred

# %% [markdown]
# # Results Data class
# for results from each parameter combination

# %%
class ResultsStore:
    def __init__(self):
        self.records = []
        self.iteration = 0

    def addResult(
        self,
        parameters,
        loss,
        nObs,
        runtime=None,
        obs=None,
        pred=None,
        rawObs=None,
        rawPred=None,
        variable=None,
    ):
        """
        Store results from one APSIM evaluation.

        obs, pred: array-like (NumPy arrays or lists)
        variable: name of fitted variable (optional)
        """
        self.iteration += 1

        record = {
            "iteration": self.iteration,
            "loss": loss,
            "n_obs": nObs,
            "runtime": runtime,
            "variable": variable,
            **{f"param_{k}": v for k, v in parameters.items()}
        }

        # Store arrays as-is (NumPy arrays are fine)
        record["obs"] = obs
        record["pred"] = pred
        record["rawObs"] = rawObs
        record["rawPred"] = rawPred

        self.records.append(record)

    def to_dataframe(self, drop_arrays=False):
        """
        Convert to DataFrame. Optionally drop obs/pred arrays.
        """
        if drop_arrays:
            return pd.DataFrame([
                {k: v for k, v in r.items() if k not in ("obs", "pred")}
                for r in self.records
            ])
        return pd.DataFrame(self.records)

def runModelGetStats(runSpec, paramSet, fittingVariables):

    db = os.path.join(runSpec["simulationPath"], 
                      runSpec["apsimFileName"].replace(".apsimx", ".db"))
    db_path = Path(db)

    # Ensure clean DB
    if db_path.exists():
        db_path.unlink()

    # Write apply file
    write_cultivar_apply_file(runSpec, paramSet)

    start = dt.datetime.now()

    # -----------------------------
    # RUN APSIM (main run)
    # -----------------------------
    nameRegex = ""
    for cultivarName in runSpec['cultivarNames']:
        if nameRegex == "":
           nameRegex = f"^.*{cultivarName}.*"
        else:
           nameRegex = "|".join([nameRegex, f"^.*{cultivarName}.*"])
           
    #print(nameRegex)
    
    result = subprocess.run(
        [APSIM_EXE,
            os.path.join(runSpec["simulationPath"], runSpec['apsimFileName']),
            "--apply", runSpec['apply_path'],
            "--simulation-names", nameRegex
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        timeout=300
    )

    output = result.stdout or ""
    if output and output.strip():
         print(output)

    endrun = dt.datetime.now()
    runtime = (endrun - start).seconds

    # -----------------------------
    # SAFE DB READ
    # -----------------------------
    if not os.path.exists(db):
        print(f"⚠️ DB not created for {runSpec['apsimFileName']} (skipping)")
        return pd.DataFrame(), runtime

    con = sqlite3.connect(db)

    try:
        tables = pd.read_sql(
            "SELECT name FROM sqlite_master WHERE type='table';",
            con
        )["name"].tolist()

        if runSpec['reportName'] not in tables:
            print(f"⚠️ Table {runSpec['reportName']} missing in {runSpec['apsimFileName']} (skipping)")
            return pd.DataFrame(), runtime

        obs_pred = pd.read_sql(f"SELECT * FROM {runSpec['reportName']}", con)

    finally:
        con.close()

    return obs_pred, runtime

# %%
def runModelItter(runSpecs, paramSet, fittingVariables, resultsStore=None, printResult=False):
    """
    Run one parameter set across all APSIM files listed in runSpecs and merge results.
    """

    allObsPred = []
    totalRuntime = 0
    itter = 0

    for runSpec in runSpecs:
        obsPred, runtime = runModelGetStats(
            runSpec=runSpec,
            paramSet=paramSet,
            fittingVariables=fittingVariables
        )

        if not obsPred.empty:
            allObsPred.append(obsPred)

        totalRuntime += runtime

        
    if len(allObsPred) == 0:
        print("❌ No valid simulations produced data")
        return 2.0

    obsPredAll = pd.concat(allObsPred, ignore_index=True)

    # Compute loss and scaled values
    loss, nObs, scObs, scPred, rawObs, rawPred = calcLoss(fittingVariables, obsPredAll)

    # Optional: store results
    if resultsStore is not None:
        resultsStore.addResult(
            parameters=paramSet,
            loss=loss,
            nObs=nObs,
            runtime=totalRuntime,
            obs=scObs,
            pred=scPred,
            rawObs=rawObs,
            rawPred=rawPred,
            variable = fittingVariables)
        
        itter = resultsStore.iteration

    if printResult:
        print(
            f"[{itter:03d}] | "
            f"{list(paramSet.values())} run completed | "
            f"{nObs} obs in {totalRuntime} seconds. | "
            f"NSE = {-loss:.3f}"
        )

    return loss


# %% [markdown]
# # Test with single file

test_params ={
         'X1' : 0.2,
         'dX2' : 0.4,
         'Y2' : 0.9
}

runSpec = {
             "cultivarNames":["PBA_Drummond"],
             "simulationPath":f"{HOME}/work/Projects/GRDC NaPA 2022/opt-chickpea",
             "apsimFileName":"NaPA.apsimx",
             "apply_path":"NaPA.apply.txt",
             "reportName":"ObsPred",
           }

testStore = ResultsStore()
runSpecs = [runSpec]
#runModelItter(runSpecs, test_params, FITTING_VARIABLES, resultsStore=testStore, printResult=True)
#df = testStore.to_dataframe()

CULTIVAR_FILE_DICT = {
     'PBA_Drummond': ['NaPA'],
     'CBA_Captain': ['NaPA'],
     'PBA_HatTrick': ['NaPA'],
     'PBA_Striker': ['NaPA']
}

def create_filesToRun_for_cultivar(cultivar_names):
    """
    Create filesToRun list for a given cultivar using mapping dictionary.
    """

    BASE_NAPA = f"{HOME}/work/Projects/GRDC NaPA 2022/opt-chickpea"

    file_list = []
    for cultivar_name in cultivar_names:
        for newFile in CULTIVAR_FILE_DICT.get(cultivar_name, []):
            if (not newFile in file_list):
                file_list.append(newFile)
        
    #print(file_list)
    filesToRun = []
    for fname in file_list:
        filesToRun.append({
            "dir": BASE_NAPA,
            "name": fname
        })

    return filesToRun

create_filesToRun_for_cultivar(["PBA_Drummond", "PBA_HatTrick"])

# %%
def create_runSpecs_for_cultivar(cultivarNames, reportName):
    runSpecs = []
    
    baseRunSpec = {"simulationPath":None,
                 "apsimFileName":None,
                   "reportName":reportName }

    filesToRun = create_filesToRun_for_cultivar(cultivarNames)
    #print(filesToRun)
    
    for fTR in filesToRun:
        fileRunSpec = baseRunSpec.copy()
        fileRunSpec["cultivarNames"] = cultivarNames
        fileRunSpec["apsimFileName"] = fTR['name'] + '.apsimx'
        fileRunSpec["apply_path"] = fileRunSpec["apsimFileName"].replace(".apsimx", ".apply.txt")
        fileRunSpec["simulationPath"] = fTR['dir']

        simsToRun = []
        result = subprocess.run(
            [APSIM_EXE, "--list-simulations", os.path.join(runSpec["simulationPath"], runSpec['apsimFileName'])],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True
        )
        output = result.stdout or ""
        if output and output.strip():
           for simName in output.split("\n"):
               for cultivarName in cultivarNames: 
                   if cultivarName in simName:
                       simsToRun.append(simName)
        fileRunSpec["SimulationNames"] = simsToRun

        runSpecs.append(fileRunSpec)
    
    return runSpecs
#create_runSpecs_for_cultivar(["PBA_HatTrick", "CBA_Captain"], "ObsPred")

# %%
test_params ={
         'Cover_X1' : 0.2,
         'Cover_dX2' : 0.4,
         'Cover_Y2' : 0.9
}

runSpecs = create_runSpecs_for_cultivar(["PBA_HatTrick", "CBA_Captain"], "ObsPred")

#storeMulti = ResultsStore()
#runModelItter(runSpecs, test_params, FITTING_VARIABLES, resultsStore=storeMulti, printResult=True)
#df = testStore.to_dataframe()

# %% [markdown]
# # Objective function
# for optimiser to interface with runModelItter

# %%
def objective(x):
    param_dict = dict(zip(paramNames, x))
   
    loss = runModelItter(RUNSPECS, param_dict, FITTING_VARIABLES, 
                         resultsStore=STORE, printResult=True)
    
    return loss

# %% [markdown]
# # Stagnation functions
# Determine if optimiser is reaching best possible fits.

# %%
# ------------------------------------------------------------
# Stagnation detection helpers
# ------------------------------------------------------------

def stagnation_detected(res, window=5, eps=None):
    """
    Detect whether the optimiser has stopped moving in parameter space.
    """
    if len(res.x_iters) < window + 1:
        return False

    recent_moves = np.linalg.norm(
        np.diff(np.array(res.x_iters[-window:]), axis=0),
        axis=1
    )

    return np.max(recent_moves) < eps


def loss_stagnated(res, window=10, tol=0.02):
    """
    Detect whether loss improvement has stalled.
    """
    if len(res.func_vals) < window:
        return False

    y_hist = np.array(res.func_vals)

    best = np.minimum.accumulate(y_hist)
    recent = best[-window:]

    return (recent[0] - recent[-1]) < tol

# # Run optimisation


# ------------------------------------------------------------
# Parameter definitions
# ------------------------------------------------------------
# ------------------------------------------------------------
# Create GP optimiser (ask / tell API)
# ------------------------------------------------------------

opt = Optimizer(
        dimensions=space_dims,
        base_estimator="GP",
        acq_func="EI",
        random_state=42)

# Initialise results store
STORE = ResultsStore()

# Initialise runSpecs
RUNSPECS = create_runSpecs_for_cultivar(CultivarToFit, ObsPredTableName)

# ------------------------------------------------------------
# Initial design: expert guess + random sampling
# ------------------------------------------------------------

print("=== Initial design: expert + random ===")

for x in expert_guesses:
    y = objective(x)
    opt.tell(x, y)

# Random space-filling design
n_initial_random = random_sample_size
random_points = space.rvs(n_initial_random, random_state=42)

for x in random_points:
    y = objective(x)
    opt.tell(x, y)

# ------------------------------------------------------------
# Scale-aware stagnation threshold
# ------------------------------------------------------------

param_ranges = np.array([dim.high - dim.low for dim in space_dims])
eps = 0.01 * np.linalg.norm(param_ranges)

# ------------------------------------------------------------
# Staged GP-guided optimisation loop
# ------------------------------------------------------------
for stage in range(max_stages):
    print(f"\n=== GP optimisation stage {stage + 1} ===")

    # Exactly stage_size new APSIM runs
    for _ in range(stage_size):
        x = opt.ask()          # propose one point
        y = objective(x)       # run APSIM exactly once
        opt.tell(x, y)         # update GP

        # ---- stopping criteria ----
    x_hist = opt.Xi
    y_hist = np.array(opt.yi)

    if stagnation_detected(
            type("Res", (), {"x_iters": x_hist}),
            window=5,
            eps=eps):
        print("Stopping: parameter-space stagnation detected.")
        break

    if loss_stagnated(
        type("Res", (), {"func_vals": y_hist}),
        window=10, tol=1e-3):
        print("Stopping: loss improvement stalled.")
        break

# ------------------------------------------------------------
# Final result summary
# ------------------------------------------------------------

X = opt.Xi
Y = opt.yi

best_idx = int(np.argmin(Y))
best_x = X[best_idx]
best_y = Y[best_idx]

print("\n=== Optimisation complete ===")
print(f"best loss: {best_y:.4f}")

for name, val in zip(paramNames, best_x):
    print(f"{name}: {val:.6f}")
    #print(f'***,{variable_paths[name]} = {str(val)}')

# # Evolution of loss results
df = STORE.to_dataframe()
df.loss.plot()
savefig("8 BranchNumber.lossEv.png")

# # Obs vs pred of best fit

# Find the best iteration (minimum loss)
best_idx = df["loss"].idxmin()
best_row = df.loc[best_idx]
best_iter = best_row["iteration"]

print(f"Best iteration: {best_iter}, NSE = {-best_row['loss']:.3f}")

# Plot Obs vs Pred for the best iteration
plt.figure()
plt.scatter(best_row["rawObs"], best_row["rawPred"], alpha=0.6)
plt.plot(
        [best_row["rawObs"].min(), best_row["rawObs"].max()],
        [best_row["rawObs"].min(), best_row["rawObs"].max()],
        "k--")
plt.xlabel("Observed Branch Number")
plt.ylabel("Predicted Branch Number")
plt.title(f"Best iteration {best_iter}, NSE={-best_row['loss']:.3f}")
#plt.show()
savefig("8 BranchNumber.predObs.png")

res = create_result(
        Xi=opt.Xi,
        yi=np.array(opt.yi),
        space=opt.space,
        specs=None,
        models=opt.models)
plot_objective(res)
savefig("8 BranchNumber.par_dep.png")

#x = 0, 0.1, 0.7,  1
#y = 0, 0,   0.93, 1

#X1 = 0.088493
#dX2: 0.672136
#Y2: 0.936155

