# =============================================================================================
# Replication script 7 of 7 for
# Rosenzweig, L. R., Bergquist, P., Hoffmann Pham, K., Rampazzo, F. and Mildenberger, M.
# (2025). "Survey sampling in the Global South using Facebook advertisements." Political
# Science Research and Methods 13: 781-797.
#
# This is the code of the posted notebook "allcountries_figures.ipynb", every code cell in its original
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
# What it produces: Figures 2-5 of the paper and Figure S1, under the names the notebook gives
# them, in replication_output/figures/: demos_for_paper_23.pdf, non_response.pdf,
# politics_kenya_indonesia.pdf, environment_mexico_indonesia.pdf, sampling_error.pdf. It draws
# them from the data_exports files that scripts 2 and 4-6 wrote.
# What it does not produce: Figure S4 (see script 5).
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
import matplotlib.lines as mlines
import matplotlib.pyplot as plt
import matplotlib.patches as mpatches
import pandas as pd
import matplotlib
import os
import sys
import numpy as np
os.environ["PATH"] += os.pathsep + 'C:\\Program Files\\MiKTeX 2.9\\miktex\\bin\\x64\\'
os.environ["PATH"] += os.pathsep + 'C:\\Program Files\\gs\\gs9.52\\bin\\'
matplotlib.rcParams['text.usetex'] = True

print(pd.__version__)
print(matplotlib.__version__)
print(np.__version__)
print(sys.version) # Python version

# ---- notebook code cell 2 ----
# Mexico attitudes, demographics, attrition
mex_att           = pd.read_csv(j38_in("data_exports/fig4_policy_mexico.csv"),                     # [fix 2] posted script: mex_att           = pd.read_csv("data_exports/fig4_policy_mexico.csv",
                                usecols = ['estimate', 'std.error', 'term', 'model'] )
mex_demo          = pd.read_csv(j38_in("data_exports/fig2_demos_mexico_unadjusted.csv"),    # [fix 2] posted script: mex_demo          = pd.read_csv("data_exports/fig2_demos_mexico_unadjusted.csv",
                                usecols = ['estimate', 'std.error', 'term', 'model'])
mex_demo_weighted = pd.read_csv(j38_in("data_exports/fig2_demos_mexico_weighted.csv"),      # [fix 2] posted script: mex_demo_weighted = pd.read_csv("data_exports/fig2_demos_mexico_weighted.csv",
                                usecols = ['estimate', 'std.error', 'term', 'model'])
mexico_regs = pd.read_csv(j38_in("data_exports/fig3_attritionreg_mexico.csv"))   # [fix 2] posted script: mexico_regs = pd.read_csv("data_exports/fig3_attritionreg_mexico.csv")


# Kenya attitudes, demographics, attrition
kenya_att  = pd.read_csv(j38_in("data_exports/fig4_behavior_kenya.csv"),    # [fix 2] posted script: kenya_att  = pd.read_csv("data_exports/fig4_behavior_kenya.csv",
                         usecols = ['mean', 'se', 'variable', 'sample', 'ci.low', 'ci.high'])
kenya_demo = pd.read_csv(j38_in("data_exports/fig2_demos_kenya.csv"),    # [fix 2] posted script: kenya_demo = pd.read_csv("data_exports/fig2_demos_kenya.csv",
                         usecols = ['mean', 'se', 'variable', 'sample', 'ci.low', 'ci.high'])
kenya_ad = pd.read_csv(j38_in("data_exports/figS1_kenya_adclicker_tab.csv"),    # [fix 2] posted script: kenya_ad = pd.read_csv("data_exports/figS1_kenya_adclicker_tab.csv",
                         usecols = ['mean', 'se', 'variable', 'sample', 'ci.low', 'ci.high', 'sample'])
kenya_regs = pd.read_csv(j38_in("data_exports/fig3_attritionreg_kenya.csv"))   # [fix 2] posted script: kenya_regs = pd.read_csv("data_exports/fig3_attritionreg_kenya.csv")

# Indonesia attitudes, demographics, attrition
ind_att          = pd.read_csv(j38_in("data_exports/fig4-5_indonesia_policy_behavior.csv"),    # [fix 2] posted script: ind_att          = pd.read_csv("data_exports/fig4-5_indonesia_policy_behavior.csv",
                               usecols = ['estimate', 'std.error', 'term', 'sample'])
ind_demo          = pd.read_csv(j38_in("data_exports/fig2_demos_indonesia.csv"),    # [fix 2] posted script: ind_demo          = pd.read_csv("data_exports/fig2_demos_indonesia.csv",
                                usecols = ['estimate', 'std.error', 'term', 'sample'])
indonesia_regs = pd.read_csv(j38_in("data_exports/fig3_attritionreg_indonesia.csv"))   # [fix 2] posted script: indonesia_regs = pd.read_csv("data_exports/fig3_attritionreg_indonesia.csv")

# All countries - Facebook audience estimates
fbpop = pd.read_csv(j38_in("data_exports/fig2_facebook_population.csv"))   # [fix 2] posted script: fbpop = pd.read_csv("data_exports/fig2_facebook_population.csv")

# ---- notebook code cell 3 ----
## Mexico
mex_att.rename(          columns = {'estimate': 'mean', 'std.error': 'se', 'term':'variable', 'model': 'source'}, inplace=True)
mex_demo.rename(         columns = {'estimate': 'mean', 'std.error': 'se', 'term':'variable', 'model': 'source'}, inplace=True)
mex_demo_weighted.rename(columns = {'estimate': 'mean', 'std.error': 'se', 'term':'variable', 'model': 'source'}, inplace=True)

## Kenya
kenya_att.columns  = [i.lower() for i in kenya_att.columns]
kenya_demo.columns = [i.lower() for i in kenya_demo.columns]
kenya_ad.columns = [i.lower() for i in kenya_ad.columns]

kenya_att.rename(columns={"sample": 'source'}, inplace=True)
kenya_demo.rename(columns={"sample": 'source'}, inplace=True)
kenya_ad.rename(columns={"sample": 'source'}, inplace=True)
kenya_regs.rename(columns={"Unnamed: 0": 'term', 'std. error': 'std.error'}, inplace=True)

## Indonesia
ind_att.rename(          columns = {'estimate': 'mean', 'std.error': 'se', 'term':'variable', 'sample': 'source'}, inplace=True)
ind_demo.rename(         columns = {'estimate': 'mean', 'std.error': 'se',  'term':'variable', 'sample': 'source'}, inplace=True)

# ---- notebook code cell 4 ----
## Mexico
mex_demo_weighted['source'] = mex_demo_weighted['source'] + " (weighted)"
mex_att['source'] = mex_att['source'].replace({
                            "Facebook (unweighted)": "Facebook Sample",
                            "Facebook (weighted)"  : "Facebook Sample (weighted)"})


## Kenya
kenya_demo['source'] = kenya_demo['source'].replace({
                            "AB Survey"     : "Afrobarometer",
                            'AB (weighted)' : 'Afrobarometer (weighted)' })


kenya_ad['source'] = kenya_ad['source'].replace({
                           'Facebook ad clickers': 'Facebook (ad clickers)'})


kenya_att['source'] = kenya_att['source'].replace({
                            'Afrobatometer (weighted)' : 'Afrobarometer (weighted)',})


## Indonesia
ind_demo['source'] = ind_demo['source'].replace({
                            "Facebook (weighted)"  : "Facebook Sample (weighted)",
                            "Facebook (unweighted)": "Facebook Sample",
                            "Dynata (unweighted)"  : "Dynata"})

ind_att['source'] = ind_att['source'].replace({
                            "Facebook (weighted)"  : "Facebook Sample (weighted)",
                            "Facebook (unweighted)": "Facebook Sample" ,
                            "Dynata (unweighted)"  : "Dynata"})

# ---- notebook code cell 5 ----
mex_demo = pd.concat([mex_demo, mex_demo_weighted[mex_demo_weighted['source'] == 'Facebook Sample (weighted)' ]])
kenya_demo = pd.concat([kenya_demo, kenya_ad])

# Add facebook populations
mex_demo = mex_demo[mex_demo['source']!= "Facebook Population"]
mex_demo = pd.concat([mex_demo, fbpop[fbpop.country=="Mexico"].drop(columns=['country'])])
kenya_demo = pd.concat([kenya_demo, fbpop[fbpop.country=="Kenya"].drop(columns=['country'])])
ind_demo = pd.concat([ind_demo, fbpop[fbpop.country=="Indonesia"].drop(columns=['country'])])

# ---- notebook code cell 6 ----
kenya_ad['variable'] = kenya_ad['variable'].replace({
                           'ad_female': 'Female',
                           'ad_old'   : '32+'})

kenya_demo['variable'] = kenya_demo['variable'].replace("No Religion", "No religion")

kenya_demo['variable'] =kenya_demo['variable'].str.title().replace({
                'Collegeplus'                      : "College degree or higher",
                'Secondary'                        : "Secondary degree",
                'Nonsec'                           : "Did not complete secondary school",
                'College Degree Or Higher'         : 'College degree or higher', 
                'Did Not Complete Secondary School': 'Did not complete secondary school',
                'Secondary Degree'                 : 'Secondary degree', 
                'Unspecified Education'            : 'Unspeicfied education',
                'Postsec'   :'Post-secondary or above', 
                'Secorless' : 'Secondary schl or less',
                'Norel'     : 'No religion', 
                'Age4'      :'60+',  
                'Age3'      :'50-59', 
                'Age2'      :'30-49',
                'Age1'      :'18-29', 
                        })

kenya_att['variable'] = kenya_att['variable'].replace({
                'attendmtg'  :'Attended meeting', 
                'protest'    : 'Protested',
                'voted'      :'Voted in 2017 election',
                "approvepres": "Approve of President",
                'freetosay'  :'Free to speak', 
                'closeparty' :'Close to political party',
                'raise'      :'Raised an issue', })


mex_demo['variable']          = mex_demo['variable'].replace({"18to29":"18-29", "30to49":"30-49", "50to59":"50-59"})
mex_demo_weighted['variable'] = mex_demo_weighted['variable'].replace({"18to29":"18-29", "30to49":"30-49", "50to59":"50-59"})

indonesia_regs['term'] = indonesia_regs['term'].replace({"fb_agegroup30-49":"Age 30-49","fb_agegroup50-59":"Age 50-59","fb_agegroup60+":"Age 60+","fb_genderMale":"Male"})
mexico_regs['term']    = mexico_regs['term'].replace({"ageFB3049":"Age 30-49","ageFB5059":"Age 50-59","ageFB60":"Age 60+","genderFBM":"Male"})
kenya_regs['term']     = kenya_regs['term'].replace({"ad_old": "Age 32+", "ad_male":"Male"})

# ---- notebook code cell 7 ----
## Kenya
kenya_att         = kenya_att.set_index(['source', 'variable'])[['mean', 'se']].unstack(level='source')
kenya_att.columns = kenya_att.columns.swaplevel()

kenya_demo         = kenya_demo.set_index(['source', 'variable'])[['mean', 'se']].unstack(level='source')
kenya_demo.columns = kenya_demo.columns.swaplevel()

kenya_regs.set_index('term', inplace=True)

## Mexico
mex_att          = mex_att.set_index(['source', 'variable'])[['mean', 'se']].unstack(level='source')
mex_att.columns  = mex_att.columns.swaplevel()

mex_demo.dropna(subset=['variable'], inplace=True) # Drop random blank columns

mex_demo         = mex_demo.set_index(['source', 'variable'])[['mean', 'se']].unstack(level='source')
mex_demo.columns = mex_demo.columns.swaplevel()

mexico_regs.set_index('term', inplace=True)


## Indonesia
ind_att          = ind_att.set_index(['source', 'variable'])[['mean', 'se']].unstack(level='source')
ind_att.columns  = ind_att.columns.swaplevel()

ind_demo         = ind_demo.set_index(['source', 'variable'])[['mean', 'se']].unstack(level='source')
ind_demo.columns = ind_demo.columns.swaplevel()

indonesia_regs.set_index('term', inplace=True)

# ---- notebook code cell 8 ----
kenya_att[('Election results', 'mean')] = np.nan
kenya_att[('Election results', 'se')] = np.nan
kenya_att.loc["Voted in 2017 election", ('Election results', 'mean')] = 0.795

# ---- notebook code cell 9 ----
mexico_regs

# ---- notebook code cell 10 ----
plot_df = mexico_regs.loc[['Male', 'Age 60+', 'Age 50-59', 'Age 30-49', ]]

# ---- notebook code cell 11 ----
styles_dictionary = {
'Facebook Sample'            : ['dodgerblue', 's', 'none'],
'Facebook Sample (weighted)' : ['dodgerblue', 's', 'full'],
'Facebook Population'        : ['navy', 's', 'full'],
'Facebook (ad clickers)'     : ['c', 's', 'left'],
'LAPOP'                      : ['tab:red', '^', 'none'],
'Afrobarometer'              : ['tab:red', '^', 'none'],
'Asiabarometer'              : ['tab:red', '^', 'none'],
'LAPOP/Afrobarometer/Asiabarometer': ['tab:red', '^', 'none'],
'Afrobarometer/Asiabarometer': ['tab:red', '^', 'none'],
'LAPOP/Asiabarometer'        : ['tab:red', '^', 'none'],
'Afrobarometer (weighted)'   : ['tab:red', '^', 'full'],
'Census'                     : ['goldenrod', 'X', 'full'],
'Dynata'                     : ['purple', 'o', 'none'],
'Dynata (weighted)'          : ['purple', 'o', 'full'],
'Election results'           : ['green', 'P', 'full']}

colors = dict((k[0], k[1][0]) for k in styles_dictionary.items())
styles = dict((k[0], k[1][1]) for k in styles_dictionary.items())
fill_styles = dict((k[0], k[1][2]) for k in styles_dictionary.items())

# ---- notebook code cell 12 ----
# Save the data for Figure 2
#mex_demo.to_csv("data_exports/fig2_mexico.csv")
#kenya_demo.to_csv("data_exports/fig2_kenya.csv")
#ind_demo.to_csv("data_exports/fig2_ind.csv")

# ---- notebook code cell 13 ----
fig, ax = plt.subplots(1,3, figsize=[18,10])

########## KENYA #############################################################################################
i=-0.35

for var in ['Facebook Sample',
            'Facebook Sample (weighted)', 
            'Facebook Population',
            'Afrobarometer', 
            'Census']:    

    plot_df = kenya_demo.loc[['Urban' , 
                              'Kikuyu', 'Luo',  
                              'No religion',  'Muslim',  'Christian',
                              'Did not complete secondary school', 'Secondary degree', 'College degree or higher',
                              '60+',  '50-59', '30-49', '18-29', 
                              'Female' ]][var].reset_index()
    
    ax[1].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8,
                 label=var.replace("Afrobarometer", "LAPOP/Afrobarometer/Asian Barometer"))
    i+=0.15
    
    
ax[1].set_yticks(range(0, plot_df.shape[0]))
ax[1].set_yticklabels(plot_df.variable.str.replace("schl", "school")
                      .replace("Did not complete secondary school", "Didn't complete \nsecondary")
                      .replace("College degree or higher", "College degree\n or higher"), size=16)

for i in range(0,13):
    ax[1].axhline(i+0.5,  color='grey', alpha=0.25, linewidth=1) # linestyle=":",

ax[1].fill_between([-0.25,1.25],8.5,12.5, alpha=0.05, color='black')
ax[1].fill_between([-0.25,1.25],2.5,5.5, alpha=0.05, color='black')
ax[1].fill_between([-0.25,1.25],-0.5,0.5, alpha=0.05, color='black')

ax[1].axhline(12.5, color='black')
ax[1].axhline(8.5, color='black')
ax[1].axhline(5.5, color='black')
ax[1].axhline(2.5, color='black')
ax[1].axhline(0.5, color='black')

ax[1].set_xlim(-0.1, 1.1)
ax[1].set_ylim(-0.5,13.5)

ax[1].grid(which='major', axis='x', alpha=0.25)

ax[1].set_title("Kenya", fontsize=18)
ax[1].set_xlabel('Proportion of respondents', fontsize=14)

########## Mexico #############################################################################################
i=-0.3

for var in ['Facebook Sample', 
            'Facebook Sample (weighted)', 
            'Facebook Population', 
            'LAPOP',  
            'Census']:
    
    plot_df = mex_demo.loc[[
                              'Divorced', 'Married', 'Single',    
                              'No religion',  'Non-Catholic',  'Catholic',
                              'Did not complete secondary school', 'Secondary degree', 'College degree or higher',
                              '60+', '50-59', '30-49',  '18-29',
                              'Female' ]][var].reset_index()
    
    ax[0].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8, label=var)
    i+=0.15
    
ax[0].set_yticks(range(0, plot_df.shape[0]))
ax[0].set_yticklabels(plot_df.variable.str.replace("Technical", "Tech.").str
                      .replace("higher", "above")
                      .replace("Did not complete secondary school", "Didn't complete\nsecondary")
                      .replace("College degree or above", "College degree\n or higher"), 
                      size=16)

for i in range(0,13):
    ax[0].axhline(i+0.5,  color='grey', alpha=0.25, linewidth=1) # linestyle=":",

ax[0].fill_between([-0.25,1.25],8.5,12.5, alpha=0.05, color='black')
ax[0].fill_between([-0.25,1.25],2.5,5.5, alpha=0.05, color='black')


ax[0].axhline(12.5, color='black')
ax[0].axhline(8.5, color='black')
ax[0].axhline(5.5, color='black')
ax[0].axhline(2.5, color='black')

ax[0].set_xlim(-0.1, 1.1)
ax[0].set_ylim(-0.5,13.5)

ax[0].grid(which='major', axis='x', alpha=0.25)

ax[0].set_title("Mexico", fontsize=18)
ax[0].set_xlabel('Proportion of respondents', fontsize=14)

########## Indonesia #############################################################################################
i=-0.4

for var in ['Facebook Sample',
            'Facebook Sample (weighted)',
            'Facebook Population', 
            'Asiabarometer',
            'Census', 
             'Dynata', 'Dynata (weighted)'
    ]:
    
    plot_df = ind_demo.loc[[ 
                            'Divorced', 'Married', 'Single',  
                            'Other religion', 'Muslim','Christian', 
                              'Did not complete secondary school', 'Secondary degree', 'College degree or higher',  
                            '60+','50-59','30-49', '18-29',
                            'Female', 
        ]][var].reset_index()
    
    ax[2].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8,
                  label=var.replace("Afrobarometer", "LAPOP/Afrobarometer/Asiabarometer"))
    i+=0.125

    
    
ax[2].set_yticks(range(0, plot_df.shape[0]))
ax[2].set_yticklabels(plot_df.variable.str.replace("schl", "school")
                      .replace("Did not complete secondary school", "Didn't complete \nsecondary")
                      .replace("College degree or higher", "College degree\n or higher"),
                      size=16)

for i in range(0,13):
    ax[2].axhline(i+0.5,  color='grey', alpha=0.25, linewidth=1) # linestyle=":",


ax[2].fill_between([-0.25,1.25],12.5,8.5, alpha=0.05, color='black')
ax[2].fill_between([-0.25,1.25],5.5,2.5, alpha=0.05, color='black')

ax[2].axhline(12.5, color='black')
ax[2].axhline(8.5, color='black')
ax[2].axhline(5.5, color='black')
ax[2].axhline(2.5, color='black')

ax[2].set_xlim(-0.1, 1.1)
ax[2].set_ylim(-0.5,13.5)

ax[2].grid(which='major', axis='x', alpha=0.25)

ax[2].set_title("Indonesia", fontsize=18)
ax[2].set_xlabel('Proportion of respondents', fontsize=14)


##############
p=[]
for i in ['Facebook Sample', 'Dynata','Facebook Sample (weighted)', 'Dynata (weighted)', 'Facebook Population', 
        'LAPOP/Afrobarometer/Asiabarometer', 'Census', 
           ]:
        patch = mlines.Line2D([], [], color=colors[i], marker=styles[i], linestyle='None',
                          fillstyle=fill_styles[i], markersize=10, label=i)
        p.append(patch)

ax[1].legend(handles=p, loc='lower center', ncol=4, bbox_to_anchor=[0.45,-0.2], fontsize=14)


ax[0].tick_params(axis='x', which='major', labelsize=14)
ax[1].tick_params(axis='x', which='major', labelsize=14)
ax[2].tick_params(axis='x', which='major', labelsize=14)

plt.subplots_adjust(left=None, bottom=None, right=None, top=None, wspace=.5, hspace=None)
plt.savefig(j38_out("figures/demos_for_paper_23.pdf"), bbox_inches='tight', dpi=100)   # [fix 3] posted script: plt.savefig("figures/demos_for_paper_23.pdf", bbox_inches='tight', dpi=100)

# ---- notebook code cell 14 ----
fig, ax = plt.subplots(1,3, sharey = True, figsize=[10,3])

# Kenya
plot_df = kenya_regs.loc[['Male', 'Age 32+', ]]

ax[1].errorbar(x= plot_df['estimate'], y = plot_df.index, xerr = 1.96*plot_df['std.error'], 
                 linestyle='None', 
                 marker='o', 
                 color='mediumseagreen')

# Mexico
plot_df = mexico_regs.loc[['Male', 'Age 60+', 'Age 50-59', 'Age 30-49', ]]

ax[0].errorbar(x= plot_df['estimate'], y = plot_df.index, xerr = 1.96*plot_df['std.error'], 
                 linestyle='None', 
                 marker='o', 
                 color='mediumseagreen')

# Indonesia
plot_df = indonesia_regs.loc[['Male', 'Age 60+', 'Age 50-59', 'Age 30-49', ]]

ax[2].errorbar(x= plot_df['estimate'], y = plot_df.index, xerr = 1.96*plot_df['std.error'], 
                 linestyle='None', 
                 marker='o', 
                 color='mediumseagreen')

# Axis styling
ax[0].axvline(0, color="grey", linestyle=":")
ax[0].set_xlim(-.2, .2)
ax[0].set_title("Mexico")

ax[1].axvline(0, color="grey", linestyle=":")
ax[1].set_xlim(-.2, .2)
ax[1].set_title("Kenya")

ax[2].axvline(0, color="grey", linestyle=":")
ax[2].set_xlim(-.2, .2)
ax[2].set_title("Indonesia")

ax[0].set_ylim(-0.5,4.5)

plt.savefig(j38_out("figures/non_response.pdf"), bbox_inches='tight', dpi=100)   # [fix 3] posted script: plt.savefig("figures/non_response.pdf", bbox_inches='tight', dpi=100)

# ---- notebook code cell 15 ----
fig, ax = plt.subplots(1,2, figsize=[20,7])

########## KENYA #############################################################################################
i=-0.275

for var in [ 'Election results', 'Facebook Sample', 'Facebook Sample (weighted)', 'Afrobarometer',]:
    
    plot_df = kenya_att.loc[[  
                    'Approve of President', 
                                'Free to speak',
                    'Close to political party', 
                    'Raised an issue', 
                    'Voted in 2017 election', 
                    'Attended meeting', 
                    'Protested'
                             ]][var].reset_index()
    

    ax[0].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8,
                  label=var, markersize=8)
    i+=0.17
    
    
ax[0].set_yticks(range(0, plot_df.shape[0]))
ax[0].set_yticklabels(plot_df['variable'])

for i in range(0,6):
    ax[0].axhline(i+0.5,  color='grey', alpha=0.4, linewidth=1) 
    
ax[0].fill_between([-0.25,1.25],2.5,6.5, alpha=0.05, color='black')
ax[0].axhline(2.5, color='black')

ax[0].set_xlim(-0.1, 1.1)
ax[0].set_ylim(-0.5,6.5)

ax[0].grid(which='major', axis='x', alpha=0.25)

ax[0].set_xlabel("Proportion of respondents", fontsize=17)

ax[0].tick_params(labelsize=16)
ax[0].set_title("Kenya", fontsize=18)

######## Indonesia ###############################################################################
i=-0.375
for var in [  'Election results','Facebook Sample','Facebook Sample (weighted)',  'Asiabarometer', 'Dynata', 'Dynata (weighted)' ]:
    plot_df = ind_att.loc[[
                            "President's party (PDI-P)", 
                            'Vote in most or every election',   
                            'Signed a petition', 'Posted online', 
                            'Voted in 2019 election', 
                            'Attended a meeting', 
                            'Protested',
                          ]][var].reset_index()
    ax[1].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8,
                  label=var,
                markersize=8)
    i+=0.15
        
ax[1].set_yticks(range(0, plot_df.shape[0]))

for i in range(0,8):
    ax[1].axhline(i+0.5,  color='grey', alpha=0.4, linewidth=1) 

ax[1].fill_between([-0.25,1.25],1.5,6.5, alpha=0.05, color='black')
ax[1].axhline(1.5, color='black')

ax[1].set_xlim(-0.1, 1.1)
ax[1].set_ylim(-0.5,6.5)

ax[1].grid(which='major', axis='x', alpha=0.25)

#ax.set_title("Kenya", fontsize=14)
ax[1].set_xlabel("Proportion of respondents", fontsize=17)
ax[1].set_yticklabels(plot_df['variable'])
ax[1].tick_params(labelsize=16)
ax[1].set_title("Indonesia", fontsize=18)
#############################

plt.subplots_adjust(left=None, bottom=None, right=None, top=None, wspace=.6, hspace=None)
p=[]
for i in ['Facebook Sample', 'Facebook Sample (weighted)', 'Dynata','Dynata (weighted)', 
          'Afrobarometer/Asiabarometer',  "Election results"]:
        patch = mlines.Line2D([], [], color=colors[i], marker=styles[i], linestyle='None',
                          fillstyle=fill_styles[i], markersize=10, label=i)
        p.append(patch)

ax[1].legend(handles=p, loc='center right', ncol=4,  fontsize=16, bbox_to_anchor=[.7,-0.2])
plt.savefig(j38_out("figures/politics_kenya_indonesia.pdf"), bbox_inches='tight', dpi=100)   # [fix 3] posted script: plt.savefig("figures/politics_kenya_indonesia.pdf", bbox_inches='tight', dpi=100)

# ---- notebook code cell 16 ----
fig, ax = plt.subplots(1,2, figsize=[20,7])

########## Mexico #############################################################################################
i=-0.2


for var in ['Facebook Sample', 'Facebook Sample (weighted)', 'LAPOP']:
    
    plot_df = mex_att[var].reset_index()
    
    ax[0].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8,
                  label=var,
               markersize=8)
    i+=0.175

    
    
ax[0].set_yticks(range(0, plot_df.shape[0]))
ax[0].set_yticklabels(plot_df['variable'], size=16)

for i in range(0,6):
    ax[0].axhline(i+0.5,  color='grey', alpha=0.4, linewidth=1) # linestyle=":",

ax[0].set_xlim(-0.1, 1.1)
ax[0].set_ylim(-0.5,6.5)


ax[0].grid(which='major', axis='x', alpha=0.25)

ax[0].set_xlabel("Proportion of respondents", fontsize=17)
ax[0].set_ylabel("$\longleftarrow$ Environment $\quad\quad\quad\quad\quad\quad$ Economic Growth $\longrightarrow$", fontsize=17)
ax[0].tick_params(labelsize=16)
ax[0].set_title("Mexico", fontsize=18)

########## Indonesia #############################################################################################
i=-0.3

for var in [ 'Facebook Sample', 'Facebook Sample (weighted)', 'Dynata', 'Dynata (weighted)' ]:
    plot_df = ind_att.loc[[ 
       'Climate change is happening', 'Climate change is human caused',
       'Climate change not at all important',
       'Climate change not too important', 
        'Climate change somewhat important',
       'Climate change very important',
        'Climate change extremely important',
                          ]][var].reset_index()
    
    ax[1].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8,
                  label=var, 
                markersize=8)
    i+=0.2

ax[1].set_yticks(range(0, plot_df.shape[0]))

for i in range(0,8):
    ax[1].axhline(i+0.5,  color='grey', alpha=0.4, linewidth=1) # linestyle=":",

ax[1].fill_between([-0.25,1.25],1.5,6.5, alpha=0.05, color='black')
ax[1].axhline(1.5, color='black')

ax[1].set_xlim(-0.1, 1.1)
ax[1].set_ylim(-0.5,6.5)

ax[1].grid(which='major', axis='x', alpha=0.25)

ax[1].set_xlabel("Proportion of respondents", fontsize=17)
ax[1].set_yticklabels(plot_df['variable'])
ax[1].legend(loc='center right', ncol=2,  fontsize=16, bbox_to_anchor=[1,-0.2])
ax[1].tick_params(labelsize=16)

ax[1].set_title("Indonesia", fontsize=18)

#############################

plt.subplots_adjust(left=None, bottom=None, right=None, top=None, wspace=.6, hspace=None)
p=[]
for i in ["Facebook Sample", "Facebook Sample (weighted)", "Dynata", "Dynata (weighted)", "LAPOP"]:
        patch = mlines.Line2D([], [], color=colors[i], marker=styles[i], linestyle='None',
                          fillstyle=fill_styles[i], markersize=10, label=i)
        p.append(patch)

ax[1].legend(handles=p, loc='center right', ncol=3,  fontsize=16, bbox_to_anchor=[.25,-0.2])
plt.savefig(j38_out("figures/environment_mexico_indonesia.pdf"), bbox_inches='tight', dpi=100)   # [fix 3] posted script: plt.savefig("figures/environment_mexico_indonesia.pdf", bbox_inches='tight', dpi=100)

# ---- notebook code cell 17 ----
fig, ax = plt.subplots(1,3, figsize=[15,7])

########## KENYA #############################################################################################

i=0.05

# This has to be plotted separately because Ad_female label is different -- later overwritten by population labels
for var in ['Facebook (ad clickers)']:    

    plot_df = kenya_demo.loc[['60+', '50-59', '30-49','18-29', 
                              'Ad_Female' ]][var].reset_index()
    
    ax[1].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8,)
    i-=0.1    
    
for var in ['Facebook Population',]:

    plot_df = kenya_demo.loc[['60+', '50-59', '30-49',  '18-29', #'32+', 
                              'Female' ]][var].reset_index()
    
    ax[1].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8,)
    i+=0.15
    
    
ax[1].set_yticks(range(0, plot_df.shape[0]))
ax[1].set_yticklabels(plot_df.variable, size=16)

for i in range(0,4):
    ax[1].axhline(i+0.5,  color='grey', alpha=0.25, linewidth=1)

ax[1].fill_between([-0.25,1.25],3.5,4.5, alpha=0.05, color='black')

ax[1].axhline(3.5, color='black')

ax[1].set_xlim(0, .7)
ax[1].set_ylim(-0.5,4.5)


ax[1].grid(which='major', axis='x', alpha=0.25)


ax[1].set_title("Kenya", fontsize=14)
ax[1].set_xlabel('Proportion of respondents', fontsize=12)

########## Mexico #############################################################################################
i=-0.05

for var in ['Facebook Population','Facebook (ad clickers)', ]:
    
    plot_df = mex_demo.loc[[ '60+', '50-59', '30-49',  '18-29','Female' ]][var].reset_index()
    
    ax[0].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8, label=var)
    i+=0.1
    
    
ax[0].set_yticks(range(0, plot_df.shape[0]))
ax[0].set_yticklabels(plot_df.variable, size=16)

for i in range(0,4):
    ax[0].axhline(i+0.5,  color='grey', alpha=0.25, linewidth=1) # linestyle=":",


ax[0].fill_between([-0.25,1.25],3.5,4.5, alpha=0.05, color='black')

ax[0].axhline(3.5, color='black')


ax[0].set_xlim(0, .7)
ax[0].set_ylim(-0.5,4.5)

ax[0].grid(which='major', axis='x', alpha=0.25)

ax[0].set_title("Mexico", fontsize=14)
ax[0].set_xlabel('Proportion of respondents', fontsize=12)

########## Indonesia #############################################################################################
i=0.05

# This has to be plotted separately because range is 21-29 --> later overwritten by population labels
for var in ['Facebook (ad clickers)',]:
    
    plot_df = ind_demo.loc[['60+','50-59','30-49', '21-29','Female', 
        ]][var].reset_index()
    
    ax[2].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8)
    
    i-=0.1

for var in ['Facebook Population',]:
    
    plot_df = ind_demo.loc[[ '60+','50-59','30-49', '18-29', 'Female', 
        ]][var].reset_index()
    
    ax[2].errorbar(x= plot_df['mean'], y = plot_df.index-i, xerr = 1.96*plot_df['se'], 
                 linestyle='None', 
                 marker=styles[var], 
                 color=colors[var], 
                 fillstyle=fill_styles[var],
                 alpha=0.8)

    
ax[2].set_yticks(range(0, plot_df.shape[0]))
ax[2].set_yticklabels(plot_df.variable, size=16)

for i in range(0,4):
    ax[2].axhline(i+0.5,  color='grey', alpha=0.25, linewidth=1) 

ax[2].fill_between([-0.25,1.25],3.5,4.5, alpha=0.05, color='black')

ax[2].axhline(3.5, color='black')

ax[2].set_xlim(0, .7)
ax[2].set_ylim(-0.5,4.5)

ax[2].grid(which='major', axis='x', alpha=0.25)

ax[2].set_title("Indonesia", fontsize=14)
ax[2].set_xlabel('Proportion of respondents', fontsize=12)


##############
p=[]
for i in ['Facebook (ad clickers)',
            'Facebook Population',
            #'Census
         ]:
        patch = mlines.Line2D([], [], color=colors[i], marker=styles[i], linestyle='None',
                          fillstyle=fill_styles[i], markersize=10, label=i)
        p.append(patch)

ax[1].legend(handles=p, loc='lower center', ncol=3, bbox_to_anchor=[0.45,-0.2], fontsize=12)


plt.subplots_adjust(left=None, bottom=None, right=None, top=None, wspace=.5, hspace=None)
plt.savefig(j38_out("figures/sampling_error.pdf"), bbox_inches='tight', dpi=100)   # [fix 3] posted script: plt.savefig("figures/sampling_error.pdf", bbox_inches='tight', dpi=100)
