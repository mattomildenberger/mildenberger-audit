# =============================================================================================
# Replication script 6 of 7 for
# Rosenzweig, L. R., Bergquist, P., Hoffmann Pham, K., Rampazzo, F. and Mildenberger, M.
# (2025). "Survey sampling in the Global South using Facebook advertisements." Political
# Science Research and Methods 13: 781-797.
#
# This is the code of the posted notebook "allcountries_fbpopulation_datacleaning.ipynb", every code cell in its original
# order as a plain Python script, with only the changes listed below, made so that it runs from
# start to finish on any computer from the posted files. No computed or plotted quantity has
# been changed. Each change is tagged "# [fix N]" beside the changed line, with the posted
# line quoted; fixes 1, 5 and 6 are the settings block below.
#   [fix 1]  Paths: the posted files are found from this script's folder; outputs go to replication_output/.
#   [fix 2]  Files are read through j38_in(): the copy an earlier script of the set wrote, if any, else the
#            posted file (or its .tab copy, the name under which the deposit serves tabular files).
#   [fix 3]  Files are written through j38_out(): to replication_output/, never over a posted file.
#   [fix 4]  File names are matched ignoring case (script 5 writes figs1_..., the notebook reads figS1_...).
#   [fix 5]  Figures are drawn off screen (matplotlib Agg backend).
#   [fix 6]  DataFrame.append, removed in pandas 2.0, is defined through pd.concat when missing.
#
# The set, in the order to run it (the posted readme's order: for Mexico and Indonesia the
# cleaning script before the analysis script, then Kenya, then the two notebooks):
#   1 J38_1_mexico_datacleaning.R          5 J38_5_kenya_analysis_replicate.R
#   2 J38_2_mexico_analysis.R              6 J38_6_allcountries_fbpopulation_datacleaning.py
#   3 J38_3_indonesia_datacleaning.R       7 J38_7_allcountries_figures.py
#   4 J38_4_indonesia_analysis.R
# To run: put the seven scripts in the posted "replication" folder (the folder holding
# readme.txt, data_exports/, figures/ and the three country folders) and run them in turn,
#   Rscript J38_1_mexico_datacleaning.R   ...   python3 J38_7_allcountries_figures.py
# from that folder or from anywhere with the full path. Each script writes only into
# replication_output/ (created inside that folder), under the same relative path the posted
# script wrote to; no posted file is written over. Where a posted script reads back a file that
# an earlier posted script overwrote in place, the corrected script reads the copy in
# replication_output/ if the set has written one, and the posted file otherwise.
#
# What it produces: data_exports/fig2_facebook_population.csv, the Facebook advertising-population
# shares that Figure 2 draws, from the three countries' posted Marketing API population pulls.
# (The posted readme calls this notebook allcountries_fbpopulation.ipynb.)
# What it does not produce: nothing in the notebook is skipped.
#
# Checked with Python 3.12.11, pandas 2.1.4, numpy 1.26.4 and matplotlib 3.10.8 on 7 December 2026
# (the posted readme names Python 3.6.10, pandas 1.1.0, numpy 1.19.2, matplotlib 3.2.2).
# =============================================================================================

# [fix 1] where the posted files are, and where this script writes. data_dir is the posted
# "replication" folder, the folder holding this script; outputs go to out_dir.
import os, re
data_dir = os.path.dirname(os.path.abspath(__file__))
out_dir = os.path.join(data_dir, "replication_output")
os.makedirs(out_dir, exist_ok=True)
def _j38_find(folder, name):
    # [fix 4] the file in folder whose name matches, ignoring case (script 5 writes
    # figs1_kenya_adclicker_tab.csv; the notebook reads figS1_kenya_adclicker_tab.csv)
    if os.path.exists(os.path.join(folder, name)):
        return os.path.join(folder, name)
    if os.path.isdir(folder):
        for n in os.listdir(folder):
            if n.lower() == name.lower():
                return os.path.join(folder, n)
    return None
def j38_posted(f):
    # [fix 2] the posted file; the deposit serves tabular files under a .tab name, so a .csv the
    # notebook names is read from its .tab copy when only that is present
    folder, name = os.path.split(os.path.join(data_dir, f))
    return _j38_find(folder, name) or _j38_find(folder, re.sub(r"\.csv$", ".tab", name)) or os.path.join(folder, name)
def j38_in(f):
    # [fix 2] the copy an earlier script of the set wrote to out_dir if there is one, else the posted file
    folder, name = os.path.split(os.path.join(out_dir, f))
    return _j38_find(folder, name) or j38_posted(f)
def j38_out(f):
    # [fix 3] where a file the notebook writes goes: the same relative path under out_dir
    o = os.path.join(out_dir, f)
    os.makedirs(os.path.dirname(o), exist_ok=True)
    print("-> writing replication_output/" + f)
    return o

# [fix 5] no screen: figures are drawn with the non-interactive Agg backend
import matplotlib
matplotlib.use("Agg")
# [fix 6] the notebooks were written for pandas 1.1.0 (posted readme) and call DataFrame.append,
# which pandas 2.0 removed; where it is missing it is defined through pd.concat, with the same result.
import pandas as _pd
if not hasattr(_pd.DataFrame, "append"):
    def _j38_append(self, other, ignore_index=False, **kw):
        if isinstance(other, _pd.Series):
            other = other.to_frame().T
        elif not isinstance(other, _pd.DataFrame):
            other = _pd.DataFrame(other)
        return _pd.concat([self, other], ignore_index=ignore_index)
    _pd.DataFrame.append = _j38_append

# ---- notebook code cell 1 ----
import pandas as pd
import numpy as np
import sys

print(pd.__version__)
print(np.__version__)
print(sys.version) # Python version

# ---- notebook code cell 2 ----
mex = pd.read_csv(j38_in("mexico replication/mexico data/mexico_facebook_population.csv"), index_col="Unnamed: 0")   # [fix 2] posted script: mex = pd.read_csv("mexico replication/mexico data/mexico_facebook_population.csv", index_col="Unnamed: 0")
ind = pd.read_csv(j38_in("indonesia replication/indonesia data/facebook_population_indonesia/indonesia_fb_with_edu.csv"))   # [fix 2] posted script: ind = pd.read_csv("indonesia replication/indonesia data/facebook_population_indonesia/indonesia_fb_with_edu.csv")
ken = pd.read_csv(j38_in("kenya replication/data sets/facebook_population_kenya/dataframe_collected_finished_1591007152.csv"), index_col = "Unnamed: 0")   # [fix 2] posted script: ken = pd.read_csv("kenya replication/data sets/facebook_population_kenya/dataframe_collected_finished_1591007152.csv", index_col = "Unnamed: 0")

# ---- notebook code cell 3 ----
for df in [ken, mex, ind]:
    
    # Remove empty columns
    df.dropna(how='all', axis=1, inplace=True)
    
    # Remove invariant columns
    for var in df.columns:
        if len(df[var].unique()) == 1:
            df.drop(labels = [var], axis=1, inplace=True)

# ---- notebook code cell 4 ----
# Remove unnecessary variables 
mex.drop(columns=["dau_audience", "timestamp"], inplace=True)
ken.drop(columns = ['all_fields', 'targeting', 'response', 'dau_audience'], inplace=True)
ind.drop(columns = ['all_fields', 'targeting', 'response', 'dau_audience'], inplace=True)

# ---- notebook code cell 5 ----
#  For Indonesia, calculate monthly active users (MAU) as the middle between the lower and upper bounds
# This is a change in how the Facebook Marketing API reports MAU, it now gives a range instead of a point estimate
ind['mau_audience'] = (ind['mau_audience_upper_bound'] + ind['mau_audience_lower_bound'])/2

# ---- notebook code cell 6 ----
# Create a single age range variable for Mexico and standardize coding
mex['age_range'] = mex['age_range_min'].astype(int).astype(str) + "_" + mex['age_range_max'].astype(str)

mex['age_range'] = mex['age_range'].replace({'18_29.0': "18-29", 
                          '30_49.0': "30-49", 
                          '50_59.0': "50-59", 
                          '60_nan': "60+"})

# ---- notebook code cell 7 ----
# Standardize age range coding for Kenya
ken['ages_ranges'] = ken['ages_ranges'].replace({"{u'min': 18}": "18+", 
                         "{u'max': 29, u'min': 18}": "18-29",
                         "{u'max': 49, u'min': 30}": "30-49", 
                         "{u'max': 59, u'min': 50}": "50-59",
                         "{u'min': 60}": "60+"})

# ---- notebook code cell 8 ----
# Standardize age range coding for Indonesia
ind['ages_ranges'] = ind['ages_ranges'].replace({
                         "{'min': 18, 'max': 29}": "18-29",
                         "{'min': 30, 'max': 49}": "30-49", 
                         "{'min': 50, 'max': 59}": "50-59",
                         "{'min': 60}": "60+"})

# ---- notebook code cell 9 ----
# Standardize gender coding
genders = {1:'Male', 2:'Female', 0:'All'}
ken['genders'] = ken.genders.replace(genders)
ind['genders'] = ind.genders.replace(genders)

mex['genders']= mex['genders'].str.title()

# ---- notebook code cell 10 ----
# Remove rows with counts across genders
ind = ind[ind['genders']!="All"].copy()
mex = mex[mex['genders']!="All"].copy()
ken= ken[ken['genders']!="All"].copy()

# Remove rows with counts across age ranges
ken = ken[ken['ages_ranges']!="18+"].copy()

# ---- notebook code cell 11 ----
# Remove rows with no scholarity recorded
ken=ken[~ken.scholarities.isna()]

# ---- notebook code cell 12 ----
for var in mex:
    if var not in ["dau_audience", "mau_audience", "timestamp"]:
        print(f"{var}: {sorted(mex[var].unique())}")

# ---- notebook code cell 13 ----
for var in ken:
    if var not in [ "mau_audience"]:
        print(f"{var}: {sorted(ken[var].astype(str).unique())}")

# ---- notebook code cell 14 ----
for var in ind:
    if var not in [ "mau_audience", 'mau_audience_upper_bound', 'mau_audience_lower_bound']:
        print(f"{var}: {sorted(ind[var].astype(str).unique())}")

# ---- notebook code cell 15 ----
# Confirm again that there are no duplicate strata in the dataset
assert(mex[['genders', 'age_range', 'education_level', 'region']].duplicated().max() == False)
assert(ken[['genders', 'ages_ranges', 'scholarities']].duplicated().max() == False)
assert(ind[['genders', 'ages_ranges', 'scholarities']].duplicated().max() == False)

# ---- notebook code cell 16 ----
# Confirm that all strata are included in the dataset
assert (ken.shape[0] == len(ken.genders.unique()) * len(ken.ages_ranges.unique()) * len(ken.scholarities.unique()))
assert (mex.shape[0] == len(mex.genders.unique()) * len(mex.age_range.unique()) * len(mex.region_name.unique()) * len(mex.education_level.unique()))
assert (ind.shape[0] == len(ind.genders.unique()) * len(ind.ages_ranges.unique()) * len(ind.scholarities.unique()))

# ---- notebook code cell 17 ----
mex['education_level'] = mex['education_level'].replace({
                                'In high school'     : "Did not complete secondary school", 
                                'Some high school'   : "Did not complete secondary school",
                                'High school grad'   : "Secondary degree", 
                                'Associate degree'   : "Secondary degree",
                                'Professional degree': "Secondary degree",
                                'In college'         : "Secondary degree", 
                                'Some college'       : "Secondary degree", 
                                'College grad'       : "College degree or higher", 
                                'In grad school'     : "College degree or higher", 
                                'Some grad school'   : "College degree or higher", 
                                'Masters degree'     : "College degree or higher", 
                                'Doctorate degree'   : "College degree or highery",  
                                'Unspecified'        : "Unspecified education"})

# ---- notebook code cell 18 ----
ken['scholarities'] = ken['scholarities'].replace( {
                          "{u'name': u'No Degree', u'or': [13]}"           :"Did not complete secondary school", 
                          "{u'name': u'In High School', u'or': [1]}"       :"Did not complete secondary school",
                          "{u'name': u'High School', u'or': [4, 5, 6, 10]}":"Secondary degree",
                          "{u'name': u'In College', u'or': [2]}"           :"Secondary degree",
                          "{u'name': u'In Grad School', u'or': [7]}"       :"College degree or higher",
                          "{u'name': u'Graduated', u'or': [3, 8, 9, 11]}"  :"College degree or higher", 
                          "{u'name': u'Unspecified', u'or': [12]}"         :"Unspecified education", })


# ---- notebook code cell 19 ----
ind['scholarities'] = ind['scholarities'].replace( {
       "{'or': [13], 'name': 'Some high school'}"    :"Did not complete secondary school", 
     "{'or': [1], 'name': 'In high school'}"         :"Did not complete secondary school", 
       "{'or': [2], 'name': 'In college'}"           :"Secondary degree",
       "{'or': [4], 'name': 'High school grad'}"     :"Secondary degree",
       "{'or': [5], 'name': 'Some college'}"         :"Secondary degree",
       "{'or': [6], 'name': 'Associate degree'}"     :"Secondary degree",
       "{'or': [10], 'name': 'Professional degree'}" :"Secondary degree",
       "{'or': [3], 'name': 'College grad'}"         :"College degree or higher",
       "{'or': [7], 'name': 'In grad school'}"       :"College degree or higher",
       "{'or': [8], 'name': 'Some grad school'}"     :"College degree or higher",
       "{'or': [9], 'name': 'Masters degree'}"       :"College degree or higher",
       "{'or': [11], 'name': 'Doctorate degree'}"    :"College degree or higher",
       "{'or': [12], 'name': 'Unspecified'}"         :"Unspecified education",
})

# ---- notebook code cell 20 ----
final_df = pd.DataFrame(columns = ["mau_audience",  'country'])

# ---- notebook code cell 21 ----
# Mexico
for var in ['genders', 'age_range', 'education_level']:
    agg = mex.groupby(var).sum()[['mau_audience']]
    agg = agg/agg.sum()
    agg['country'] = 'Mexico'
    final_df = final_df.append(agg)

# ---- notebook code cell 22 ----
# Kenya 
for var in ['genders', 'ages_ranges', 'scholarities']:
    agg = ken.groupby(var).sum()[['mau_audience']]
    agg = agg/agg.sum()
    agg['country'] = 'Kenya'
    final_df = final_df.append(agg)

# ---- notebook code cell 23 ----
# Indonesia
for var in ['genders', 'ages_ranges', 'scholarities']:
    agg = ind.groupby(var).sum()[['mau_audience']]
    agg = agg/agg.sum()
    agg['country'] = 'Indonesia'
    final_df = final_df.append(agg)

# ---- notebook code cell 24 ----
final_df.index.names = ["variable"]
final_df.rename(columns = {"mau_audience":'mean'}, inplace=True)
final_df['source'] = "Facebook Population"

# ---- notebook code cell 25 ----
final_df.to_csv(j38_out("data_exports/fig2_facebook_population.csv"))   # [fix 3] posted script: final_df.to_csv("data_exports/fig2_facebook_population.csv")
