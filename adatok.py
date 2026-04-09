# -*- coding: utf-8 -*-
"""
Created on Sun Dec 21 19:22:43 2025

@author: Loki
"""
import requests
import pandas as pd

########## Ukran adatok ###################################
CDX_API = "https://web.archive.org/cdx/search/cdx"

params = {
    "url": "oryxspioenkop.com/2022/02/attack-on-europe-documenting-ukrainian.html",
    "output": "json",
    "filter": "statuscode:200",
    "collapse": "timestamp:8",  # napi bontás (YYYYMMDD)
}

response = requests.get(CDX_API, params=params)
data = response.json()

df = pd.DataFrame(data[1:], columns=data[0])
print(df.head())

from pathlib import Path
import time

output_dir = Path("ukran_loss")
output_dir.mkdir(exist_ok=True)

for _, row in df.iterrows():
    timestamp = row["timestamp"]
    archive_url = f"https://web.archive.org/web/{timestamp}/https://www.oryxspioenkop.com/2022/02/attack-on-europe-documenting-ukrainian.html"

    html = requests.get(archive_url).text
    
    file_path = output_dir / f"oryx_{timestamp}.html"
    file_path.write_text(html, encoding="utf-8")
    
    time.sleep(10)  # kesleltetes
    
    
from bs4 import BeautifulSoup

def extract_text(html_path):
    soup = BeautifulSoup(html_path.read_text(encoding="utf-8"), "html.parser")
    return soup.get_text(separator=" ")


#### ADATOK KINYERESE #######
import re

### dronadatok kinyerese - FUGGVENY ###
def extract_uav_combat_losses(text):
    uav_pattern = r"Unmanned Aerial Vehicles\s*\((\d+)"   
    ucav_pattern = r"Unmanned Combat Aerial Vehicles\s*\((\d+)"
    
    tanks = r"Tanks\s*\((\d+)"
    inf_fight = r"Infantry Fighting Vehicles\s*\((\d+)"
    arm_pers = r"Armoured Personnel Carriers\s*\((\d+)"
    arm_fight = r"Armoured Fighting Vehicles\s*\((\d+)"
    self_prop_art = r"Self-Propelled Artillery\s*\((\d+)"
    self_prop_aa = r"Self-Propelled Anti-Aircraft Guns\s*\((\d+)"

    uav_match = re.search(uav_pattern, text)
    ucav_match = re.search(ucav_pattern, text)
    
    tanks_match= re.search(tanks, text)
    inf_fight_match = re.search(inf_fight, text)
    arm_pers_match = re.search(arm_pers, text)
    arm_fight_match = re.search(arm_fight, text)
    self_prop_art_match = re.search(self_prop_art, text)
    self_prop_aa_match = re.search(self_prop_aa, text)
    
    ### dronok keresese
    if uav_match:
        uav_total = int(uav_match.group(1))
    else:
        uav_total = 0
    
    if ucav_match:
        ucav_total = int(ucav_match.group(1))
    else:
        ucav_total = 0    
        
    ### harci jarmuvek keresese
    if tanks_match:
        tanks_total = int(tanks_match.group(1))
    else:
        tanks_total = 0   
        
    if inf_fight_match:
        inf_fight_total = int(inf_fight_match.group(1))
    else:
        inf_fight_total = 0    
                
    if arm_pers_match:
        arm_pers_total = int(arm_pers_match.group(1))
    else:
        arm_pers_total = 0    
        
    if arm_fight_match:
        arm_fight_total = int(arm_fight_match.group(1))
    else:
        arm_fight_total = 0    
        
    if self_prop_art_match:
        self_prop_art_total = int(self_prop_art_match.group(1))
    else:
        self_prop_art_total = 0    
        
    if self_prop_aa_match:
        self_prop_aa_total = int(self_prop_aa_match.group(1))
    else:
        self_prop_aa_total = 0    
                
    return (uav_total, ucav_total, tanks_total,
            inf_fight_total, arm_pers_total, arm_fight_total,
            self_prop_art_total, self_prop_aa_total)



records = []
for file in output_dir.glob("*.html"):
    date = file.stem.split("_")[1][:8]
    text = extract_text(file)
    
    uav = extract_uav_combat_losses(text)[0]
    ucav = extract_uav_combat_losses(text)[1]
    tank = extract_uav_combat_losses(text)[2]
    inf_fight = extract_uav_combat_losses(text)[3]
    arm_pers = extract_uav_combat_losses(text)[4]
    arm_fight = extract_uav_combat_losses(text)[5]
    self_prop_art = extract_uav_combat_losses(text)[6]
    self_prop_aa = extract_uav_combat_losses(text)[7]
    
    records.append({
        "date": date,
        "uav_losses": uav,
        "ucav_losses": ucav,
        "tank_losses": tank,
        "inf_fight_losses": inf_fight,
        "arm_person_losses": arm_pers,
        "arm_fight_losses": arm_fight,
        "self_prop_art_losses": self_prop_art,
        "self_prop_aa_losses": self_prop_aa
    })

df_losses = pd.DataFrame(records)
df_losses["date"] = pd.to_datetime(df_losses["date"])
df_losses.sort_values("date", inplace=True)

df_losses.to_csv("ukran_losses.csv", index=False, encoding="utf-8")



##################### Orosz adatok ######################
CDX_API = "https://web.archive.org/cdx/search/cdx"

params = {
    "url": "oryxspioenkop.com/2022/02/attack-on-europe-documenting-equipment.html",
    "output": "json",
    "filter": "statuscode:200",
    "collapse": "timestamp:8",  # napi bontás (YYYYMMDD)
}

response = requests.get(CDX_API, params=params)
data = response.json()

df = pd.DataFrame(data[1:], columns=data[0])
print(df.head())

from pathlib import Path
import time

output_dir = Path("orosz_loss")
output_dir.mkdir(exist_ok=True)

for _, row in df.iterrows():
    timestamp = row["timestamp"]
    archive_url = f"https://web.archive.org/web/{timestamp}/https://www.oryxspioenkop.com/2022/02/attack-on-europe-documenting-equipment.html"

    html = requests.get(archive_url).text
    
    file_path = output_dir / f"oryx_{timestamp}.html"
    file_path.write_text(html, encoding="utf-8")
    
    time.sleep(10)  # kesleltetes


records = []
for file in output_dir.glob("*.html"):
    date = file.stem.split("_")[1][:8]
    text = extract_text(file)
    
    uav = extract_uav_combat_losses(text)[0]
    ucav = extract_uav_combat_losses(text)[1]
    tank = extract_uav_combat_losses(text)[2]
    inf_fight = extract_uav_combat_losses(text)[3]
    arm_pers = extract_uav_combat_losses(text)[4]
    arm_fight = extract_uav_combat_losses(text)[5]
    self_prop_art = extract_uav_combat_losses(text)[6]
    self_prop_aa = extract_uav_combat_losses(text)[7]
    
    records.append({
        "date": date,
        "uav_losses": uav,
        "ucav_losses": ucav,
        "tank_losses": tank,
        "inf_fight_losses": inf_fight,
        "arm_person_losses": arm_pers,
        "arm_fight_losses": arm_fight,
        "self_prop_art_losses": self_prop_art,
        "self_prop_aa_losses": self_prop_aa
    })

df_losses = pd.DataFrame(records)
df_losses["date"] = pd.to_datetime(df_losses["date"])
df_losses.sort_values("date", inplace=True)

df_losses.to_csv("orosz_losses.csv", index=False, encoding="utf-8")
