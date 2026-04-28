import pandas as pd
import time
import os

df = pd.read_csv("data/power_streaming_data.csv")

for i in range(20):
    batch = df.sample(5)
    path = f"stream_input/batch_{i:02d}.csv"
    batch.to_csv(path, index=False, header=True)
    print(f"[batch {i + 1}/20] wrote 5 rows -> {path}")
    time.sleep(10)
