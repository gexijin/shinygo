#!/usr/bin/env bash
set -euo pipefail

# ==================== Logging ====================
# All output goes to both terminal and logfile
SCRIPT_DIR="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"
LOGFILE="${SCRIPT_DIR}/get_r_linux_$(date +%Y%m%d_%H%M%S).log"
exec > >(tee -a "${LOGFILE}") 2>&1
echo "Logging to: ${LOGFILE}"

# ==================== Config ====================
VER="${R_VERSION:-4.5.1}"   # override with env R_VERSION=...

# Candidate URLs — match the host Ubuntu version so shared libs are compatible.
# Posit (formerly RStudio) publishes prebuilt R debs per Ubuntu release.
UBUNTU_VER="$(lsb_release -rs 2>/dev/null | tr -d '.')"  # e.g. "2404"
CANDIDATES=(
  "https://cdn.posit.co/r/ubuntu-${UBUNTU_VER}/pkgs/r-${VER}_1_amd64.deb"
  "https://cdn.posit.co/r/ubuntu-2404/pkgs/r-${VER}_1_amd64.deb"
  "https://cdn.posit.co/r/ubuntu-2204/pkgs/r-${VER}_1_amd64.deb"
  "https://cdn.posit.co/r/ubuntu-2004/pkgs/r-${VER}_1_amd64.deb"
)

# Stage R at the production layout — matches main.js getRuntime()
# (path.join(rp, 'runtime', 'R.linux')) and build-electron-linux.yml.
ELECTRON_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
RDEST="${ELECTRON_DIR}/runtime/R.linux"

TMP="$(mktemp -d)"
cleanup(){ rm -rf "$TMP"; }
trap cleanup EXIT

DEB_PATH=""
for URL in "${CANDIDATES[@]}"; do
  echo "Trying ${URL} ..."
  if curl -fL --retry 3 --connect-timeout 20 -o "${TMP}/R.deb" "${URL}"; then
    DEB_PATH="${TMP}/R.deb"
    echo "Downloaded: ${URL}"
    break
  fi
done

if [[ -z "${DEB_PATH}" ]]; then
  echo "ERROR: Unable to download R ${VER} deb for Linux (tried ${#CANDIDATES[@]} URLs)." >&2
  exit 1
fi

echo "Extracting deb ..."
dpkg-deb -x "${DEB_PATH}" "${TMP}/extracted"

# Locate the R home inside the extracted deb (typically /opt/R/x.y.z)
RHOME="$(find "${TMP}/extracted" -type f -name 'Rscript' -path '*/bin/Rscript' -print -quit || true)"
if [[ -z "${RHOME}" ]]; then
  echo "ERROR: Rscript not found in extracted deb:" >&2
  find "${TMP}/extracted" -maxdepth 4 -print
  exit 1
fi
RHOME="$(dirname "$(dirname "${RHOME}")")"   # strip bin/Rscript -> R home

echo "Copying R runtime to ${RDEST} ..."
rm -rf "${RDEST}"
mkdir -p "$(dirname "${RDEST}")"
cp -a "${RHOME}" "${RDEST}"

# Fix hardcoded paths and replace Rscript ELF with a portable wrapper.
bash "$(dirname "$0")/patch_r_linux.sh" "${RDEST}"

RSCRIPT="${RDEST}/bin/Rscript"

echo "R version:"
${RSCRIPT} -e 'cat(R.version.string, "\n")'
echo "✅ Linux R runtime ready at: ${RDEST}"

# ==================== Pandoc (needed by rmarkdown for HTML reports) ====================
# rmarkdown shells out to the pandoc binary; it's not an R package, so
# install.packages() can't fetch it. Ship the official static build alongside
# R. See main.js getRuntime() for the matching PATH/RSTUDIO_PANDOC wiring.
PANDOC_VER="${PANDOC_VERSION:-3.11}"
PANDOC_DEST="${ELECTRON_DIR}/runtime/pandoc.linux"
curl -fL --retry 3 --connect-timeout 20 -o "${TMP}/pandoc.tar.gz" \
  "https://github.com/jgm/pandoc/releases/download/${PANDOC_VER}/pandoc-${PANDOC_VER}-linux-amd64.tar.gz"
tar -xzf "${TMP}/pandoc.tar.gz" -C "${TMP}"
mkdir -p "${PANDOC_DEST}"
cp "${TMP}/pandoc-${PANDOC_VER}/bin/pandoc" "${PANDOC_DEST}/pandoc"
chmod +x "${PANDOC_DEST}/pandoc"
echo "✅ pandoc ${PANDOC_VER} ready at: ${PANDOC_DEST}/pandoc"

# ==================== System Dependencies (dev) ====================
# Build deps for ShinyGO's packages (igraph needs glpk + libxml2; the
# graphics stack needs png/fontconfig/freetype/harfbuzz/fribidi). Most
# packages come as PPM binaries, so this covers the few that compile.
echo ""
echo "==================== Installing system build dependencies (dev) ===================="

sudo apt-get update -qq
sudo apt-get install -y --no-install-recommends \
  build-essential cmake gfortran libcurl4-openssl-dev libssl-dev libxml2-dev \
  libpng-dev libglpk-dev libfontconfig1-dev libfreetype6-dev libharfbuzz-dev \
  libfribidi-dev

# ==================== Install ShinyGO's R packages ====================
# Same installer and pinned snapshot as the build workflows, so a local run
# matches what ships.
echo ""
echo "==================== Installing ShinyGO R packages ===================="

LIB="${RDEST}/library"
echo "Library : ${LIB}"
echo ""

# Suppress the developer's user library (default ~/R/x86_64-pc-linux-gnu-library/...)
# so packages it considers "already installed" there are still installed
# into the bundled runtime. R treats the literal string "NULL" as "no user
# library"; --vanilla alone is not enough.
R_LIBS_USER=NULL ${RSCRIPT} --vanilla "${SCRIPT_DIR}/install_packages.R" "${LIB}"

echo "✅ ShinyGO R packages installed"
