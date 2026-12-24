# e) find  water stress from Gatton, Wagga 
# f) find temperature ... from northam, kalkee, dooen
# g, h) water + temp from different crop stages 
# water: Flowering Podding Maturity
# temp: DegreeDays300 DegreeDays600 Flowering Podding 

import datetime as dt
import pandas as pd
import numpy as np 
import matplotlib.pyplot as plt
import matplotlib.dates as mdates
#import MathsUtilities as MUte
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
grpP = subprocess.run(
    args = ["/usr/bin/grep", "\\*\\*\\*" , "6 NodeNumber.par" ],
    capture_output=True, text=True)
csvString = grpP.stdout.replace("***,", "")
df = pd.read_csv(io.StringIO(csvString))
defaultPars = df.groupby(['Cultivar'])['Command'].apply(list).to_dict()
#defaultPars = {}

paramNames = [
    #"wX1",
    #"wY1",
    "tX1",
    "tY1"
]

space_dims = [
        #Real(0.25, 1.0, name=paramNames[0]),
        #Real(0.25, 1.0, name=paramNames[1]),
        Real(0.5, 1.0, name=paramNames[0]),
        Real(0.5, 1.0, name=paramNames[1])]

space = Space(space_dims)

# Expert guess (must be list of lists)
expert_guesses = [[0.9, 0.8]]#, 0.9, 0.8]]


# Fitting options
ObsPredTableName = "ObsPred"
random_sample_size = 100
stage_size = 16
max_stages = 10

HOME = os.getenv("HOME")
FITTING_VARIABLES = ['Chickpea.Leaf.Canopy.LAI'] #[Chickpea].AboveGround.Wt 'Chickpea.MaxLAI'

APSIM_EXE = f"{HOME}/src/ApsimXNaPA/bin/Debug/net10.0/Models"

variable_paths = {
         #"wX1": '[Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAIWaterStressFactor.XYPairs.X',
         #"wY1": '[Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAIWaterStressFactor.XYPairs.Y',
         "tX1": '[Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAITempStressFactor.XYPairs.X',
         "tY1": '[Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAITempStressFactor.XYPairs.Y'
}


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

    cultivar_name = runSpec["cultivarName"]
    # Build command list
    lines.append(f"delete all [Replacements].Cultivars")
    lines.append(f"add new Folder to [Replacements] name Cultivars")
    lines.append(f"delete all [Replacements].Cultivars.{cultivar_name}")
    lines.append(f"add [{cultivar_name}] to Replacements.Cultivars")
    for line in defaultPars[cultivar_name]:
        lines.append(f'[Replacements].Cultivars.{cultivar_name}.Command += {line}')

    #lines.append(f"[Replacements].Cultivars.{cultivar_name}.Command += [Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAITempStressFactor.XYPairs.X = 0.25, {parameters['wX1']}")
    #lines.append(f"[Replacements].Cultivars.{cultivar_name}.Command += [Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAITempStressFactor.XYPairs.Y = 0.25, {parameters['wY1']}")

    lines.append(f"[Replacements].Cultivars.{cultivar_name}.Command += [Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAITempStressFactor.XYPairs.X = 0.5, {parameters['tX1']}")
    lines.append(f"[Replacements].Cultivars.{cultivar_name}.Command += [Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAITempStressFactor.XYPairs.Y = 0.5, {parameters['tY1']}")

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
        cultivar,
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
            "cultivar": cultivar,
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
    nameRegex = f"^.*{runSpec['cultivarName']}.*$"
    #nameRegex = f"^(?=.*{runSpec['cultivarName']})(?=.*(Gatton|Wagga)).*$"
    #nameRegex = f"^(?=.*{runSpec['cultivarName']})(?=.*(Bolgart|Northam|Kalkee|Dooen)).*$"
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
            # remove late obsns for temperature
            obsPred = obsPred[~ (obsPred['Observed.HarvestStage'].str.contains('Podding') |
                         obsPred['Observed.HarvestStage'].str.contains('Maturity') |
                         obsPred['Observed.HarvestStage'].str.contains('MachineHarvest'))]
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
            cultivar=runSpecs[0]["cultivarName"],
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
             "wX1" : 0.9,
    "wY1" : 0.8,
    "tX1" : 0.7,
    "tY1" : 0.6
}

runSpec = {
             "cultivarName":"CBA_Captain",
             "simulationPath":os.getcwd(),
             "apsimFileName":"NaPA.apsimx",
             "apply_path":"NaPA.apply.txt",
             "reportName":"ObsPred",
           }

#testStore = ResultsStore()
#runSpecs = [runSpec]
#runModelItter(runSpecs, test_params, FITTING_VARIABLES, resultsStore=testStore, printResult=True)
#df = testStore.to_dataframe()


CULTIVAR_FILE_DICT = {
     'PBA_Drummond': ['NaPA'],
     'CBA_Captain': ['NaPA'],
     'PBA_HatTrick': ['NaPA'],
     'PBA_Striker': ['NaPA']
}

def create_filesToRun_for_cultivar(cultivar_name):
    """
    Create filesToRun list for a given cultivar using mapping dictionary.
    """

    BASE_NAPA = os.getcwd()

    file_list = []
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

create_filesToRun_for_cultivar("PBA_Drummond")

# %%
def create_runSpecs_for_cultivar(cultivarName, reportName):
    runSpecs = []
    
    baseRunSpec = {"cultivarName":cultivarName,
                   "simulationPath":None,
                   "apsimFileName":None,
                   "reportName":reportName }

    filesToRun = create_filesToRun_for_cultivar(cultivarName)
    #print(filesToRun)
    
    for fTR in filesToRun:
        fileRunSpec = baseRunSpec.copy()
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
               if cultivarName in simName:
                   simsToRun.append(simName)
        fileRunSpec["SimulationNames"] = simsToRun

        runSpecs.append(fileRunSpec)
    
    return runSpecs
#create_runSpecs_for_cultivar("PBA_HatTrick, "ObsPred")

# %%
test_params ={
         #'RUE' : 1.2,
         'AMax' : 0.0007,
         'LAI_dx1' : 0.1,
         'LAI_x2' : 0.5
}

runSpecs = create_runSpecs_for_cultivar("CBA_Captain", "ObsPred")

#storeMulti = ResultsStore()
#runModelItter(runSpecs, test_params, FITTING_VARIABLES, resultsStore=storeMulti, printResult=True)
#df = testStore.to_dataframe()


# %% [markdown]
# # Objective function
# for optimiser to interface with runModelItter

# %%
def objective(x,runSpecs, Store):
    param_dict = dict(zip(paramNames, x))
   
    loss = runModelItter(runSpecs, param_dict, FITTING_VARIABLES, 
                         resultsStore=Store, printResult=True)
    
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
def doit(CultivarToFit):
    opt = Optimizer(
        dimensions=space_dims,
        base_estimator="GP",
        acq_func="EI",
        random_state=42)

    # Initialise results store
    STORE = ResultsStore()

    # Initialise runSpecs
    runSpecs = create_runSpecs_for_cultivar(CultivarToFit, ObsPredTableName)

    # ------------------------------------------------------------
    # Initial design: expert guess + random sampling
    # ------------------------------------------------------------

    print("=== Initial design: expert + random ===")

    for x in expert_guesses:
        y = objective(x, runSpecs, STORE)
        opt.tell(x, y)

    # Random space-filling design
    n_initial_random = random_sample_size
    random_points = space.rvs(n_initial_random, random_state=42)

    for x in random_points:
        y = objective(x, runSpecs, STORE)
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
            y = objective(x, runSpecs, STORE) # run APSIM exactly once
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

    # # Evolution of loss results
    df = STORE.to_dataframe()
    df.loss.plot()
    savefig(f"7g LAI.{CultivarToFit}.lossEv.png")
    plt.close()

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
    plt.xlabel("Observed LAI")
    plt.ylabel("Predicted LAI")
    plt.title(f"Best iteration {best_iter}, NSE={-best_row['loss']:.3f}")
    savefig(f"7g LAI.{CultivarToFit}.predObs.png")
    plt.close()

    res = create_result(
        Xi=opt.Xi,
        yi=np.array(opt.yi),
        space=opt.space,
        specs=None,
        models=opt.models)
    plot_objective(res)
    savefig(f"7g LAI.{CultivarToFit}.par_dep.png")
    plt.close()

    for par in defaultPars[CultivarToFit]:
        if ',' in par:
           print('***,' + CultivarToFit + ",\"" + par + '\"')
        else:
           print('***,' + CultivarToFit + "," + par)

   
    #print(f'***,{CultivarToFit},"[Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAIWaterStressFactor.XYPairs.X = 0.25, ' + str(res.x[0]) + '"')
    #print(f'***,{CultivarToFit},"[Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAIWaterStressFactor.XYPairs.Y = 0.25, ' + str(res.x[1]) +'"')
    print(f'***,{CultivarToFit},"[Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAITempStressFactor.XYPairs.X = 0.5, ' + str(res.x[0]) + '"')
    print(f'***,{CultivarToFit},"[Leaf].TotalCarbonDemand.TotalDMDemand.DeltaLAIPotential.Vegetative.Delta.LAITempStressFactor.XYPairs.Y = 0.5, ' + str(res.x[1]) +'"')

print(f"***,Cultivar,Command")
for v in ["CBA_Captain",  "PBA_Striker", "PBA_Drummond", "PBA_HatTrick"]: #, 
    doit(v)

