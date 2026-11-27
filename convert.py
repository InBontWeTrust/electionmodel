import json
import pandas as pd

with open("VIC_STATE_ELECTORAL.json") as f:
    topo = json.load(f)

metadata = topo["objects"]["VIC_STATE_ELECTORAL_shp"]["geometries"]

mapping = pd.DataFrame([
    {
        "SE_PID": g["properties"]["SE_PID"],
        "Electorate": g["properties"]["NAME"]
    }
    for g in metadata
])

mapping = mapping.drop_duplicates()
mapping.to_csv("electorate_mapping.csv", index=False)