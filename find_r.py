import glob
import subprocess
import os

def find_rscript():
    possible_paths = [
        r"C:\Program Files\R\R-*\bin\Rscript.exe",
        r"C:\Program Files\R\R-*\bin\x64\Rscript.exe",
        r"C:\Program Files (x86)\R\R-*\bin\Rscript.exe",
        r"C:\R\R-*\bin\Rscript.exe",
    ]
    for pattern in possible_paths:
        matches = glob.glob(pattern)
        if matches:
            return sorted(matches)[-1]
    try:
        result = subprocess.run(['where', 'Rscript'], capture_output=True, text=True, shell=True)
        if result.returncode == 0:
            return result.stdout.strip().split('\n')[0]
    except:
        pass
    return None

print(find_rscript())
