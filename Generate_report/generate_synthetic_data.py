"""Generate independent fictional Sihek monitoring inputs; no original observations are read.
Requires Python 3, numpy and openpyxl. Run: python generate_synthetic_data.py [output_folder]
"""
from pathlib import Path
from datetime import datetime, date, time, timedelta
import argparse, json, hashlib, sys
import openpyxl
import numpy as np
from openpyxl import Workbook
from openpyxl.styles import Font, PatternFill, Alignment
from openpyxl.worksheet.datavalidation import DataValidation

SEED = 240821
TAXA = [
 ('Aran','Araneae (Spiders)','cane_spiders'),
 ('Blat','Blattodea (Cockroaches)','cockroaches'),
 ('Cole','Coleoptera (Beetles)','terrestrial_arthropods'),
 ('Derm','Dermaptera (Earwigs)','terrestrial_arthropods'),
 ('Dipl','Diplopoda (Millipedes)','terrestrial_arthropods'),
 ('Dipt','Diptera (Flies)','flying_arthropods'),
 ('Gast','Gastropoda (Slugs/Snails)','others'),
 ('Geck','Geckos','geckos'),
 ('Geop','Geophilomorpha (Soil Centipedes)','terrestrial_arthropods'),
 ('Hemi','Hemiptera (True Bugs)','flying_arthropods'),
 ('Hiru','Hirudinea (Leeches)','others'),
 ('Hyme','Hymenoptera (Wasps/Bees)','flying_arthropods'),
 ('Isop','Isopoda (Isopods)','terrestrial_arthropods'),
 ('Lepi','Lepidoptera (Butterflies/Moths)','flying_arthropods'),
 ('Odon','Odonata (Dragonflies)','flying_arthropods'),
 ('Orth','Orthoptera (Grasshoppers/Crickets)','flying_arthropods'),
 ('Scor','Scorpiones','terrestrial_arthropods'),
 ('Worm','Worms (Platyhelminthes/Nematoda/Annelida)','others'),
 ('COCO','Coconut Crab (Birgus latro)','carnivorous_crabs'),
 ('PHC','Purple hermit crab (Coenobita brevimanus)','carnivorous_crabs'),
 ('SHC','Strawberry hermit crab (Coenobita perlatus)','carnivorous_crabs'),
 ('OLC','Orange land crab (Cardisoma carnifex)','terrestrial_crabs'),
 ('PLC','Purple land crab (Tuerkayana rotundum)','terrestrial_crabs'),
 ('Crin','Geograpsus crinipes','terrestrial_crabs'),
 ('Gray','Geograpsus grayi','terrestrial_crabs'),
 ('Deca','Other Decapoda (Crabs)','terrestrial_arthropods')]
GROUPS=['cane_spiders','carnivorous_crabs','cockroaches','flying_arthropods','geckos','others','terrestrial_arthropods','terrestrial_crabs']
# Structural island mapping required by the existing analysis code (not inferred from observations).
ISLAND=['Holei_Eastern','Holei_Eastern','Sand','Kaula_Paradise','Kaula_Paradise','Kaula_Paradise','Kaula_Paradise','Holei_Eastern','Sand','Holei_Eastern','Holei_Eastern','Holei_Eastern','Holei_Eastern','ECooper','Holei_Eastern','Holei_Eastern','ECooper','ECooper','ECooper','WCooper','WCooper','WCooper','WCooper','ECooper','ECooper','ECooper','ECooper','ECooper','ECooper','ECooper']
DATES=[(2022,8),(2023,2),(2023,8),(2024,2),(2024,8),(2025,2),(2025,8),(2026,2)]
MEANS=dict(zip(GROUPS,[1.5,2.0,5.0,2.3,1.3,1.8,2.2,2.5]))
# Invented trajectories; deliberately unrelated to measured changes.
SLOPES=dict(zip(GROUPS,[0.04,-0.05,0.015,0.10,-0.025,0.03,-0.04,0.045]))
ACO_HEADER=['Patch','Structure ID (GNX + ANX)','Surveyed (dd.mm.yyyy)','Repaired (dd.mm.yyyy)','Replaced (dd.mm.yyyy)','Moved (dd.mm.yyyy)','Decay',None,None,None,'Notes','Photo']
ACO_SUB=[None]*6+['None','Light','Medium','Heavy',None,None]
META_HEADER=['Patch','Date (dd.mm.yyyy)','Start Time','End Time','Survey Time','Observers','Weather',None,None,'Notes']
META_SUB=[None]*6+['Clouds','Rain','Wind',None]

def workbook(kind):
 w=Workbook();s=w.active;s.title={'ACO':'ACO','meta':'meta_data','taxa':'group count'}[kind]
 w.properties.creator='Synthetic demonstration generator'
 w.properties.lastModifiedBy='Synthetic demonstration generator'
 w.properties.title='SYNTHETIC monitoring data - not field observations'
 w.properties.description=f'Independent fictional observations. Fixed seed {SEED}. No original records retained.'
 # Fix administrative timestamps rather than retaining source workbook metadata.
 w.properties.created=w.properties.modified=datetime(2026,1,1)
 if kind=='ACO': headers,sub=ACO_HEADER,ACO_SUB
 elif kind=='meta': headers,sub=META_HEADER,META_SUB
 else:
  headers=['Patch','Date (dd.mm.yyyy)','Survey Type','Structure ID (GNX + ANX)']
  sub=[None]*4
  for ab,label,group in TAXA: headers += [label,None,None];sub += ['P_'+ab,'Approx_'+ab,'Number_'+ab]
  headers += ['Other','Notes'];sub += [None,None]
 s.append(headers);s.append(sub)
 for row in s.iter_rows(min_row=1,max_row=2):
  for c in row:
   c.font=Font(name='Calibri',size=10,bold=True,color='FFFFFF')
   c.fill=PatternFill('solid',fgColor='386A7C');c.alignment=Alignment(wrap_text=True,vertical='center')
 s.row_dimensions[1].height=48;s.row_dimensions[2].height=28
 s.freeze_panes='E3' if kind=='taxa' else 'C3'
 s.sheet_properties.pageSetUpPr.fitToPage=True
 s.page_setup.orientation='landscape';s.page_setup.paperSize=s.PAPERSIZE_A4
 s.page_setup.fitToWidth=1;s.page_setup.fitToHeight=0
 s.print_title_rows='1:2'
 for col in ['A','B','C','D']:s.column_dimensions[col].width=16
 if kind=='taxa':
  from openpyxl.utils import get_column_letter
  for col in range(5,83):s.column_dimensions[get_column_letter(col)].width=12
 s.sheet_view.zoomScale=85
 return w,s

def duration_time(minutes):
 return (datetime(1900,1,1)+timedelta(minutes=int(minutes))).time()

def build(dest):
 rng=np.random.Generator(np.random.PCG64(SEED));dest=Path(dest);dest.mkdir(parents=True,exist_ok=True)
 for sub in ['ACO_data','meta_data','taxa_data','history','cleaned/ACO_data','cleaned/meta_data','cleaned/taxa_data','processed/long','processed/percent','processed/summary']:(dest/sub).mkdir(parents=True,exist_ok=True)
 plot_effect=rng.lognormal(0,0.25,30)
 taxon_effect={ab:float(rng.uniform(0.65,1.4)) for ab,_,_ in TAXA}
 metrics={'seed':SEED,'rounds':8,'plots_per_round':30,'taxa':26,'groups':8,'raw_workbooks':24,'description':'All observations independently simulated; only schema and required programme identifiers retained.'}
 for rd,(year,month) in enumerate(DATES,1):
  wa,sa=workbook('ACO');wm,sm=workbook('meta');wt,st=workbook('taxa')
  # New missingness examples chosen by fixed rules, not copied from field records.
  missing_plots={5,11} if rd==2 else ({9} if rd==7 else set())
  for patch in range(1,31):
   dt=datetime(year,month,10+int(rng.integers(0,6)))
   observed=patch not in missing_plots
   start_min=int(rng.integers(8*60,15*60));duration=int(rng.integers(18,43));end_min=start_min+duration
   sm.append([patch,dt if observed else None,duration_time(start_min) if observed else None,duration_time(end_min) if observed else None,duration_time(duration) if observed else None,
    ['DemoAlpha, DemoBeta','DemoGamma, DemoDelta','DemoAlpha, DemoEpsilon'][int(rng.integers(0,3))] if observed else None,
    str(rng.choice(['clear','partly cloudy','overcast'])) if observed else None,
    str(rng.choice(['no rain','light rain','heavy rain'],p=[.65,.30,.05])) if observed else None,
    str(rng.choice(['no wind','light wind','strong wind'],p=[.35,.55,.10])) if observed else None,
    'Synthetic example: routine survey.' if observed and patch==1 else None])
   if rd==3 and patch==11: sm.cell(patch+2,7).value=None
   ids=[(f'A {patch}.{i}','Arboreal ACO') for i in range(1,6)]+[(f'G {patch}.{i}','Ground ACO') for i in range(1,6)]
   for pos,(ident,typ) in enumerate(ids):
    severity=int(rng.choice(4,p=[.46,.31,.16,.07]));action=[None]*4
    if observed:
     action[0]=dt
     if severity==2:action[1]=dt
     if severity==3:action[2]=dt
     if rng.random()<.04:action[3]=dt
    sa.append([patch,ident]+action+[bool(observed and severity==j) for j in range(4)]+['Synthetic example: cover condition reviewed.' if patch==1 and pos==0 else None,None])
   ids += [(f'SA {patch}','Sweep net count - Arboreal'),(f'SG {patch}','Sweep net count - Ground'),(f'VA {patch}','Visual - Arboreal'),(f'VG {patch}','Visual - Ground')]
   for ident,typ in ids:
    # Illustrate discontinued sweeps without deleting required template rows.
    active=observed and not(rd==8 and ident.startswith(('SA ','SG ')))
    row=[patch,dt if active else None,typ,ident]
    for ab,label,group in TAXA:
     if not active: row += [None,None,None];continue
     # No parameter in this model is estimated from confidential observations.
     mu=MEANS[group]*taxon_effect[ab]*plot_effect[patch-1]
     mu*=float(np.exp(SLOPES[group]*(rd-5)))
     mu*=1.08 if ISLAND[patch-1] in ['ECooper','WCooper'] and rd>5 else 1
     mu*=0.75 if ident.startswith(('SA ','SG ','VA ','VG ')) else 1
     small=bool(rng.random()<.20)
     count=int(rng.negative_binomial(1.8,1.8/(1.8+mu))) if rng.random()<.42 else 0
     # Independent missing-count examples among genuine zeros and positives.
     if rng.random()<.012: count=None
     approx=bool(count is not None and count>=10 and rng.random()<.12)
     if approx:count=max(10,int(round(count/10)*10))
     row += [small,approx,count]
    row += [None,'Synthetic example: observation checked.' if patch==1 and ident.startswith('A ') and ident.endswith('.1') else None]
    st.append(row)
  for r in sa.iter_rows(min_row=3):
   for c in r[2:6]: c.number_format='dd.mm.yyyy'
  for r in sm.iter_rows(min_row=3):
   r[1].number_format='dd.mm.yyyy'
   for c in r[2:5]:c.number_format='hh:mm:ss'
  for r in st.iter_rows(min_row=3):r[1].number_format='dd.mm.yyyy'
  for w,path in [(wa,dest/f'ACO_data/ACO_round_{rd}.xlsx'),(wm,dest/f'meta_data/meta_data_round_{rd}.xlsx'),(wt,dest/f'taxa_data/taxa_data_round_{rd}.xlsx')]:w.save(path)
 metrics['generator_versions']={'python':sys.version.split()[0], 'numpy':np.__version__, 'openpyxl':openpyxl.__version__, 'random_generator':'PCG64'}
 metrics['missing_plot_examples']={'2':[5,11],'7':[9]}
 (dest/'SYNTHETIC_DATA.txt').write_text('SYNTHETIC DEMONSTRATION DATA ONLY\nAll observations, dates, observers, weather and maintenance records are fictional.\nThese inputs demonstrate software functionality and cannot reproduce the confidential report findings.\nReplace the entire data directory in a separate clean copy of the code; never mix with real cached data.\n',encoding='utf-8')
 (dest/'synthetic_manifest.json').write_text(json.dumps(metrics,indent=2)+'\n')
 return metrics

if __name__=='__main__':
 p=argparse.ArgumentParser(description=__doc__);p.add_argument('output_folder',nargs='?',default='data');a=p.parse_args();print(json.dumps(build(a.output_folder),indent=2))
