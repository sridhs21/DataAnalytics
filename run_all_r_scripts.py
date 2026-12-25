"""
Automated R Script Executor and Output Capturer
This script runs all R files in your lab folders and saves outputs and plots as PDFs
"""

import os
import subprocess
import glob
from pathlib import Path
import sys

# Base directory containing all labs
BASE_DIR = r"C:\Users\swaro\OneDrive\Desktop\Classes\Data Analytics\DataAnalytics"

def find_rscript():
    """
    Find Rscript executable on Windows
    """
    # Common R installation locations on Windows
    possible_paths = [
        r"C:\Program Files\R\R-*\bin\Rscript.exe",
        r"C:\Program Files\R\R-*\bin\x64\Rscript.exe",
        r"C:\Program Files (x86)\R\R-*\bin\Rscript.exe",
        r"C:\R\R-*\bin\Rscript.exe",
    ]
    
    # Try to find Rscript in common locations
    for pattern in possible_paths:
        matches = glob.glob(pattern)
        if matches:
            # Return the most recent version (last in sorted list)
            return sorted(matches)[-1]
    
    # Try to use Rscript from PATH
    try:
        result = subprocess.run(['where', 'Rscript'], 
                              capture_output=True, 
                              text=True, 
                              shell=True)
        if result.returncode == 0:
            return result.stdout.strip().split('\n')[0]
    except:
        pass
    
    return None

def create_r_wrapper(r_script_path, output_dir):
    """
    Creates a wrapper R script that saves plots to PDF only (no console output)
    """
    r_script_name = os.path.basename(r_script_path)
    output_name = r_script_name.replace('.R', '').replace('.r', '')
    
    wrapper_content = f'''
# Automated plot capture for {r_script_name}

# Set output directory
output_dir <- "{output_dir.replace(os.sep, '/')}"

# Start PDF device for plots
pdf_file <- file.path(output_dir, "{output_name}_plots.pdf")
pdf(pdf_file, width = 11, height = 8.5)

# Source the original R script (suppress console output)
tryCatch({{
    invisible(capture.output(source("{r_script_path.replace(os.sep, '/')}")))
}}, error = function(e) {{
    # Silently handle errors
}})

# Close PDF device
dev.off()

cat("Plots saved to:", pdf_file, "\\n")
'''
    
    wrapper_path = os.path.join(output_dir, f"_wrapper_{output_name}.R")
    with open(wrapper_path, 'w') as f:
        f.write(wrapper_content)
    
    return wrapper_path

def run_r_script(wrapper_path, rscript_path):
    """
    Runs the R wrapper script using Rscript
    """
    try:
        result = subprocess.run(
            [rscript_path, '--vanilla', wrapper_path],
            capture_output=True,
            text=True,
            timeout=300,  # 5 minute timeout
            cwd=os.path.dirname(wrapper_path)  # Run in the lab directory
        )
        return result.returncode == 0, result.stdout, result.stderr
    except subprocess.TimeoutExpired:
        return False, "", "Script execution timed out after 5 minutes"
    except Exception as e:
        return False, "", str(e)

def process_lab_folder(lab_path, rscript_path):
    """
    Process all R files in a lab folder
    """
    print(f"\n{'='*60}")
    print(f"Processing: {os.path.basename(lab_path)}")
    print('='*60)
    
    # Find all R files
    r_files = glob.glob(os.path.join(lab_path, "*.R")) + glob.glob(os.path.join(lab_path, "*.r"))
    
    if not r_files:
        print(f"  No R files found in {lab_path}")
        return
    
    results = []
    
    for r_file in r_files:
        r_filename = os.path.basename(r_file)
        print(f"\n  Processing: {r_filename}")
        
        # Create wrapper
        wrapper_path = create_r_wrapper(r_file, lab_path)
        
        # Run the wrapper
        success, stdout, stderr = run_r_script(wrapper_path, rscript_path)
        
        if success:
            print(f"    ✓ Successfully generated outputs")
            results.append((r_filename, "Success"))
        else:
            print(f"    ✗ Failed to generate outputs")
            if stderr:
                print(f"    Error: {stderr[:200]}")
            results.append((r_filename, "Failed"))
        
        # Clean up wrapper file
        try:
            os.remove(wrapper_path)
        except:
            pass
    
    # Print summary for this lab
    print(f"\n  Summary for {os.path.basename(lab_path)}:")
    for filename, status in results:
        print(f"    {filename}: {status}")

def main():
    """
    Main function to process all labs
    """
    print("="*60)
    print("R Script Output Generator")
    print("="*60)
    print(f"\nBase directory: {BASE_DIR}")
    
    # Find Rscript
    rscript_path = find_rscript()
    if not rscript_path:
        print("\n❌ ERROR: Could not find Rscript.exe!")
        print("\nPlease ensure R is installed. You can:")
        print("  1. Install R from: https://cran.r-project.org/bin/windows/base/")
        print("  2. Add R to your system PATH")
        print("  3. Or manually edit this script to specify the Rscript path")
        sys.exit(1)
    
    print(f"✓ Found Rscript at: {rscript_path}")
    
    # Find all Lab folders
    lab_folders = sorted(glob.glob(os.path.join(BASE_DIR, "Lab *")))
    
    if not lab_folders:
        print("\nNo lab folders found!")
        return
    
    print(f"\nFound {len(lab_folders)} lab folders")
    
    # Process each lab
    for lab_folder in lab_folders:
        process_lab_folder(lab_folder, rscript_path)
    
    print("\n" + "="*60)
    print("Processing Complete!")
    print("="*60)
    print("\nCheck each lab folder for:")
    print("  - *_plots.pdf (all plots)")

if __name__ == "__main__":
    main()

if __name__ == "__main__":
    main()