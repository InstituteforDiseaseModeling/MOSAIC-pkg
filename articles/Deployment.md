# Deployment

## Overview

This guide shows how to deploy MOSAIC on remote virtual machines or
compute clusters for production use and large-scale simulations. MOSAIC
provides ready-to-use bash scripts that handle all installation steps
automatically.

The deployment scripts are **non-interactive** and execute remotely via
`ssh user@host 'bash -s' < script.sh`. All scripts are available in the
`vm/` directory of the MOSAIC-pkg repository.

------------------------------------------------------------------------

## Complete VM Setup

The `vm/setup_mosaic.sh` script installs R, system dependencies, MOSAIC
package, and Python components from scratch on Ubuntu/Debian systems.

### Execution Options

**Option 1: Direct from GitHub (recommended)**

No local files needed - downloads and executes the latest script
directly:

``` sh
curl -fsSL https://raw.githubusercontent.com/InstituteforDiseaseModeling/MOSAIC-pkg/main/vm/setup_mosaic.sh | ssh user@host 'bash -s'
```

**Option 2: From local MOSAIC repository**

If you have MOSAIC-pkg cloned locally (from the Developer Setup in the
Installation vignette):

``` sh
ssh user@host 'bash -s' < ~/MOSAIC/MOSAIC-pkg/vm/setup_mosaic.sh
```

### Script Contents

`vm/` is not shipped inside the installed package, so this listing
appears only when the vignette is built from a source checkout. In an
installed copy, read the script in the repository at
`MOSAIC-pkg/vm/setup_mosaic.sh`.

``` bash
#!/bin/bash
set -e  # Exit on any error

# Create timestamped log file
LOG_FILE="mosaic_install_$(date +%Y%m%d_%H%M%S).log"
exec > >(tee -a "$LOG_FILE")
exec 2>&1

echo "======================================"
echo "MOSAIC VM Setup Script"
echo "======================================"
echo "Logging to: $LOG_FILE"
echo ""

# Check OS version
OS_VERSION=$(lsb_release -rs 2>/dev/null || echo "unknown")
OS_CODENAME=$(lsb_release -cs 2>/dev/null || echo "unknown")
echo "Detected OS: Ubuntu $OS_VERSION ($OS_CODENAME)"

if [ "$OS_VERSION" != "20.04" ]; then
  echo "WARNING: This script is optimized for Ubuntu 20.04"
  echo "You are running Ubuntu $OS_VERSION - installation may encounter issues"
  echo "Press Ctrl+C to cancel, or wait 5 seconds to continue..."
  sleep 5
fi
echo ""

# Clean up previous failed installations
echo "[0/8] Cleaning up previous installation attempts..."
rm -rf ~/.local/share/r-miniconda 2>/dev/null || true
rm -rf ~/.virtualenvs 2>/dev/null || true
rm -rf ~/.conda 2>/dev/null || true
sudo rm -rf /root/.local/share/r-miniconda 2>/dev/null || true
sudo rm -rf /root/.virtualenvs 2>/dev/null || true
echo "Cleanup complete"
echo ""

# Update system
echo "[1/8] Updating system packages..."
sudo apt-get update
sudo apt-get upgrade -y

# Install essential build tools
echo "[2/8] Installing essential build tools..."
sudo apt-get install -y \
  git \
  ca-certificates \
  build-essential \
  gfortran \
  cmake

# Install R and dependencies
echo "[3/8] Installing R (>= 4.1.1)..."
sudo apt-get install -y software-properties-common dirmngr
wget -qO- https://cloud.r-project.org/bin/linux/ubuntu/marutter_pubkey.asc | sudo tee -a /etc/apt/trusted.gpg.d/cran_ubuntu_key.asc
sudo add-apt-repository "deb https://cloud.r-project.org/bin/linux/ubuntu $(lsb_release -cs)-cran40/"
sudo apt-get update
sudo apt-get install -y r-base r-base-dev

# Install system dependencies for geospatial operations and R packages
echo "[4/8] Installing system libraries (GDAL, PROJ, GEOS, HDF5)..."
sudo apt-get install -y \
  gdal-bin libgdal-dev \
  libproj-dev proj-bin \
  libgeos-dev libgeos++-dev \
  libudunits2-dev \
  libcurl4-openssl-dev \
  libssl-dev \
  libxml2-dev \
  libfontconfig1-dev \
  libharfbuzz-dev \
  libfribidi-dev \
  libfreetype6-dev \
  libpng-dev \
  libtiff5-dev \
  libjpeg-dev \
  libhdf5-dev \
  zlib1g-dev

# Note: cmake (installed above) allows s2 R package to build Abseil from source
# Note: libarrow-dev removed - arrow R package will compile from source
# This takes longer but avoids repository configuration issues

# Install Python 3.9+
echo "[5/8] Installing Python 3.9+..."
sudo apt-get install -y \
  python3 \
  python3-pip \
  python3-venv \
  python3-dev

# Verify Python version
PYTHON_VERSION=$(python3 --version 2>&1 | grep -oP '\d+\.\d+' | head -1)
PYTHON_MAJOR=$(echo $PYTHON_VERSION | cut -d. -f1)
PYTHON_MINOR=$(echo $PYTHON_VERSION | cut -d. -f2)

if [ "$PYTHON_MAJOR" -lt 3 ] || ([ "$PYTHON_MAJOR" -eq 3 ] && [ "$PYTHON_MINOR" -lt 9 ]); then
  echo "WARNING: Python $PYTHON_VERSION detected, but >= 3.9 required"
  echo "Attempting to install Python 3.9..."
  sudo add-apt-repository -y ppa:deadsnakes/ppa
  sudo apt-get update
  sudo apt-get install -y python3.9 python3.9-venv python3.9-dev
  sudo update-alternatives --install /usr/bin/python3 python3 /usr/bin/python3.9 1
  echo "Python 3.9 installed and set as default"
else
  echo "Python $PYTHON_VERSION detected (OK)"
fi

# Install critical geospatial R packages first (these often fail)
echo "[6/8] Installing critical geospatial R packages..."
sudo Rscript -e "
options(repos = c(CRAN = 'https://cloud.r-project.org'))

# Install remotes
if (!requireNamespace('remotes', quietly = TRUE)) {
  install.packages('remotes')
}

# Install geospatial packages one by one with error checking
cat('Installing sf...\n')
if (!requireNamespace('sf', quietly = TRUE)) {
  install.packages('sf', configure.args = '--with-proj-lib=/usr/lib')
  if (!requireNamespace('sf', quietly = TRUE)) {
    stop('Failed to install sf package')
  }
}

cat('Installing terra (version compatible with GEOS 3.8)...\n')
if (!requireNamespace('terra', quietly = TRUE)) {
  # Ubuntu 20.04 has GEOS 3.8, but current terra requires GEOS 3.10+
  # Install terra 1.7-71 (last version compatible with GEOS 3.8)
  remotes::install_version('terra', version = '1.7.71', repos = 'https://cloud.r-project.org')
  if (!requireNamespace('terra', quietly = TRUE)) {
    stop('Failed to install terra package')
  }
}

cat('Installing raster (version compatible with terra 1.7-71)...\n')
if (!requireNamespace('raster', quietly = TRUE)) {
  # Latest raster requires terra >= 1.8.5, but we have terra 1.7-71
  # Install raster 3.6-26 (compatible with terra 1.7-71)
  remotes::install_version('raster', version = '3.6.26', repos = 'https://cloud.r-project.org')
  if (!requireNamespace('raster', quietly = TRUE)) {
    stop('Failed to install raster package')
  }
}

cat('Geospatial packages installed successfully\n')
"

# Now install MOSAIC with all dependencies
echo "[7/8] Installing MOSAIC R package..."
sudo Rscript -e "options(repos = c(CRAN = 'https://cloud.r-project.org')); \
  remotes::install_github('InstituteforDiseaseModeling/MOSAIC-pkg', dependencies = TRUE, upgrade = 'never')"

# Install Python dependencies (run as user, not root)
echo "[8/8] Installing Python dependencies..."
Rscript -e "MOSAIC::install_dependencies(force = TRUE)"

# Configure R wrapper for Ubuntu 20.04 GLIBCXX compatibility
echo "Configuring R wrapper for Ubuntu 20.04 compatibility..."
if [ "$OS_VERSION" = "20.04" ]; then
  echo "  Creating r-mosaic-R and r-mosaic-Rscript wrappers..."

  # Create ~/bin directory
  mkdir -p ~/bin

  # Create R wrapper script with auto-detection of libstdc++ location
  cat > ~/bin/r-mosaic-R <<'EOF'
#!/usr/bin/env bash
# Find a modern libstdc++ inside common reticulate env locations
candidates=(
  "$HOME/.virtualenvs/r-mosaic/lib/libstdc++.so.6"
  "$HOME/.local/share/r-miniconda/envs/r-mosaic/lib/libstdc++.so.6"
  "$HOME/.local/share/r-miniconda/envs/r-reticulate/lib/libstdc++.so.6"
)
for f in "${candidates[@]}"; do
  if [ -f "$f" ] && strings "$f" 2>/dev/null | grep -q "GLIBCXX_3\.4\.29"; then
    export LD_PRELOAD="$f${LD_PRELOAD:+:$LD_PRELOAD}"
    export LD_LIBRARY_PATH="$(dirname "$f")${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
    break
  fi
done
# Preload libexpat from conda environment to avoid system's old version
if [ -f "$HOME/.virtualenvs/r-mosaic/lib/libexpat.so.1" ]; then
  export LD_PRELOAD="$HOME/.virtualenvs/r-mosaic/lib/libexpat.so.1${LD_PRELOAD:+:$LD_PRELOAD}"
fi
# Set R library path to include user library
export R_LIBS_USER="$HOME/R/library"
# If we later want to hard-pin Python for reticulate:
[ -x "$HOME/.virtualenvs/r-mosaic/bin/python" ] && export RETICULATE_PYTHON="$HOME/.virtualenvs/r-mosaic/bin/python"
exec R "$@"
EOF
  chmod +x ~/bin/r-mosaic-R
  # Shebang guard: a corrupted (indented) shebang makes the kernel fall back to
  # /bin/sh (dash), which dies on the bash array with `Syntax error: "(" unexpected`.
  head -1 ~/bin/r-mosaic-R | grep -q '^#!' || { echo "ERROR: ~/bin/r-mosaic-R shebang malformed (not at column 0)"; exit 1; }

  # Create Rscript wrapper with same logic
  cat > ~/bin/r-mosaic-Rscript <<'EOF'
#!/usr/bin/env bash
# Same preload logic for Rscript
candidates=(
  "$HOME/.virtualenvs/r-mosaic/lib/libstdc++.so.6"
  "$HOME/.local/share/r-miniconda/envs/r-mosaic/lib/libstdc++.so.6"
  "$HOME/.local/share/r-miniconda/envs/r-reticulate/lib/libstdc++.so.6"
)
for f in "${candidates[@]}"; do
  if [ -f "$f" ] && strings "$f" 2>/dev/null | grep -q "GLIBCXX_3\.4\.29"; then
    export LD_PRELOAD="$f${LD_PRELOAD:+:$LD_PRELOAD}"
    export LD_LIBRARY_PATH="$(dirname "$f")${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
    break
  fi
done
# Preload libexpat from conda environment to avoid system's old version
if [ -f "$HOME/.virtualenvs/r-mosaic/lib/libexpat.so.1" ]; then
  export LD_PRELOAD="$HOME/.virtualenvs/r-mosaic/lib/libexpat.so.1${LD_PRELOAD:+:$LD_PRELOAD}"
fi
# Set R library path to include user library
export R_LIBS_USER="$HOME/R/library"
[ -x "$HOME/.virtualenvs/r-mosaic/bin/python" ] && export RETICULATE_PYTHON="$HOME/.virtualenvs/r-mosaic/bin/python"
exec Rscript "$@"
EOF
  chmod +x ~/bin/r-mosaic-Rscript
  head -1 ~/bin/r-mosaic-Rscript | grep -q '^#!' || { echo "ERROR: ~/bin/r-mosaic-Rscript shebang malformed (not at column 0)"; exit 1; }

  # Ensure launchers are first on PATH for this session and future shells
  export PATH="$HOME/bin:$PATH"
  if ! grep -q 'export PATH="$HOME/bin:$PATH"' ~/.bashrc; then
    echo 'export PATH="$HOME/bin:$PATH"' >> ~/.bashrc
  fi

  echo "  ✓ Created r-mosaic-R wrapper at ~/bin/r-mosaic-R"
  echo "  ✓ Created r-mosaic-Rscript wrapper at ~/bin/r-mosaic-Rscript"
  echo "  ✓ Added ~/bin to PATH in ~/.bashrc"
else
  echo "  Skipping wrapper creation (only needed for Ubuntu 20.04)"
fi

# Verify installation
echo ""
echo "Verifying installation..."
Rscript -e "
  library(MOSAIC)
  result <- tryCatch({
    MOSAIC::check_dependencies()
    TRUE
  }, error = function(e) {
    cat('ERROR:', e\$message, '\n')
    FALSE
  })
  if (!result) quit(status = 1)
"

if [ $? -eq 0 ]; then
  echo ""
  echo "======================================"
  echo "Installation complete and verified!"
  echo "======================================"
  echo ""
  echo "Installation Summary:"
  echo "  - R version: $(R --version | head -1)"
  echo "  - Python version: $(python3 --version)"
  echo "  - MOSAIC R package: $(Rscript -e "cat(as.character(packageVersion('MOSAIC')))" 2>/dev/null)"
  echo "  - Python environment: ~/.virtualenvs/r-mosaic"
  echo "  - Conda location: ~/.local/share/r-miniconda"
  echo ""
  echo "Next steps:"
  echo "  1. Test MOSAIC: Rscript -e 'library(MOSAIC); MOSAIC::check_dependencies()'"
  echo "  2. View documentation: https://institutefordiseasemodeling.github.io/MOSAIC-pkg/"
  echo "  3. Report issues: https://github.com/InstituteforDiseaseModeling/MOSAIC-pkg/issues"
  echo ""
  echo "Full installation log saved to: $LOG_FILE"
else
  echo ""
  echo "======================================"
  echo "Installation completed with errors"
  echo "======================================"
  echo ""
  echo "Please check the error messages above and try the following:"
  echo "  1. Review the full log: cat $LOG_FILE"
  echo "  2. Check system requirements: Ubuntu 20.04, 8GB RAM, 20GB disk"
  echo "  3. Re-run this script (it will clean up previous attempts)"
  echo "  4. Report issues: https://github.com/InstituteforDiseaseModeling/MOSAIC-pkg/issues"
  echo ""
  echo "Full installation log saved to: $LOG_FILE"
  exit 1
fi
```

------------------------------------------------------------------------

## Minimal VM Setup

If R \>= 4.1.1 is already installed on your VM, use
`vm/setup_mosaic_minimal.sh`.

### Execution Options

**Option 1: Direct from GitHub (recommended)**

``` sh
curl -fsSL https://raw.githubusercontent.com/InstituteforDiseaseModeling/MOSAIC-pkg/main/vm/setup_mosaic_minimal.sh | ssh user@host 'bash -s'
```

**Option 2: From local MOSAIC repository**

``` sh
ssh user@host 'bash -s' < ~/MOSAIC/MOSAIC-pkg/vm/setup_mosaic_minimal.sh
```

### What it does

This script follows the complete setup but skips the system upgrade, the
R installation and the pinned geospatial R packages (steps 1, 3 and 6 of
`setup_mosaic.sh`). It needs the `remotes` package already installed. It
installs:

- System libraries (GDAL, PROJ, GEOS, UDUNITS, Python)
- MOSAIC R package from GitHub, into `~/R/library`
- Python dependencies (TensorFlow, for the suitability model only –
  simulation and calibration are pure R and need no Python)
- Verifies installation with
  [`check_dependencies()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/check_dependencies.md)

Both scripts start by deleting `~/.virtualenvs`, `~/.conda` and
`~/.local/share/r-miniconda` left by earlier attempts, so run them only
on a VM where those directories hold nothing you need.

------------------------------------------------------------------------

## Parallel Execution

For running multiple simulations in parallel on a cluster:

``` r

library(MOSAIC)

# Enable parallel execution across available cores
control <- mosaic_control_defaults()
control$parallel$enable  <- TRUE
control$parallel$n_cores <- parallel::detectCores() - 1

# Keep this example small so it finishes quickly
control$calibration$n_simulations <- 500
control$calibration$n_iterations  <- 1

# run_MOSAIC() needs a root directory (see the Installation vignette)
dir_output <- path.expand("~/MOSAIC/output/ETH_parallel")
dir.create(dir_output, recursive = TRUE, showWarnings = FALSE)
set_root_directory("~/MOSAIC")

result <- run_MOSAIC(
  config     = get_location_config(iso = "ETH"),
  priors     = get_location_priors(iso = "ETH"),
  dir_output = dir_output,
  control    = control,
  resume     = FALSE
)
```

------------------------------------------------------------------------

## Troubleshooting

**Python issues** (only affects
[`est_suitability()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/est_suitability.md);
simulation and calibration are pure R):

``` r

# Check Python configuration
reticulate::py_config()

# Reset if needed
remove_python_env()
install_dependencies(force = TRUE)
```

------------------------------------------------------------------------

## Next Steps

After deployment, see the **“Running MOSAIC”** vignette to learn model
execution.
