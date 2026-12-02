#!/usr/bin/env bash
set -euo pipefail

stage=$1
root=$(cygpath -u "$2")
revision=$3
jobs=$4
architecture=$5
shift 5
case "$architecture" in
x64)
  prefix=mingw-w64-ucrt-x86_64
  compiler=gcc
  cxx=g++
  triple=x86_64-w64-mingw32
  compiler_packages=("$prefix-gcc" "$prefix-libgccjit")
  ;;
arm64)
  prefix=mingw-w64-clang-aarch64
  compiler=clang
  cxx=clang++
  triple=aarch64-w64-mingw32
  compiler_packages=("$prefix-clang" "$prefix-binutils")
  ;;
*) echo "Unsupported build architecture: $architecture" >&2; exit 1 ;;
esac
packages=(
  autoconf automake make texinfo git diffutils patch tar gzip findutils
  "${compiler_packages[@]}" "$prefix-pkgconf" "$prefix-texinfo"
  "$prefix-gnutls" "$prefix-libtree-sitter" "$prefix-libxml2" "$prefix-sqlite"
  "$prefix-librsvg" "$prefix-libwebp" "$prefix-giflib" "$prefix-libjpeg-turbo"
  "$prefix-libpng" "$prefix-libtiff" "$prefix-lcms2" "$prefix-harfbuzz"
  "$prefix-freetype" "$prefix-xpm-nox" "$prefix-zlib"
)

case "$stage" in
update)
  if [[ ! -s /etc/pacman.d/gnupg/pubring.gpg ]]; then
    pacman-key --init
    pacman-key --populate msys2
  fi
  # A fresh shell finishes updates after the MSYS2 core runtime is replaced.
  pacman -Syu --noconfirm
  ;;
dependencies)
  missing=()
  for package in "${packages[@]}"; do
    if ! pacman -Q "$package" >/dev/null 2>&1; then missing+=("$package"); fi
  done
  if ((${#missing[@]})); then
    pacman -S --needed --noconfirm "${missing[@]}" || {
      echo 'Dependency installation failed. If the package database is stale, rerun with -UpdateTools.' >&2
      exit 1
    }
  fi
  ;;
source)
  source_dir="$root/source"
  fresh=0
  if [[ ! -d "$source_dir/.git" ]]; then
    git -c core.autocrlf=false clone --filter=blob:none --no-checkout https://github.com/emacs-mirror/emacs.git "$source_dir"
    fresh=1
  fi
  cd "$source_dir"
  git config core.autocrlf false
  [[ "$fresh" == 1 || -z "$(git status --porcelain --untracked-files=normal)" ]] || {
    echo 'Source checkout has local changes; refusing to overwrite them.' >&2
    exit 1
  }
  if ! git cat-file -e "$revision^{commit}" 2>/dev/null; then
    git fetch origin "$revision"
  fi
  git -c core.autocrlf=false checkout --detach "$revision"
  for fix in abc802ee2eb0b1663349ddf22a461f8e54a383fb 044b0203267db3b7912325d076d79a79000afe75; do
    git merge-base --is-ancestor "$fix" HEAD || {
      echo "Required upstream security fix is missing: $fix" >&2
      exit 1
    }
  done
  ;;
build)
  candidate=$(cygpath -u "$1")
  shift
  export CC="$compiler" CXX="$cxx" CFLAGS=-O2 CXXFLAGS=-O2 CPPFLAGS='' LDFLAGS='' PKG_CONFIG=pkg-config
  mkdir -p "$candidate/build" "$candidate/install"
  source_dir="$root/source"
  if [[ "$architecture" == arm64 ]]; then
    source_dir="$candidate/source"
    mkdir -p "$source_dir"
    git -C "$root/source" archive "$revision" | tar -xf - -C "$source_dir"
    (cd "$root/arm64-inputs" && sha256sum --check inputs.sha256)
    cd "$source_dir"
    while read -r _checksum name; do
      [[ "$name" == *.patch ]] || continue
      input="$root/arm64-inputs/$name"
      if patch --dry-run --batch --forward --fuzz=0 -p1 -i "$input" >/dev/null 2>&1; then
        patch --batch --forward --fuzz=0 -p1 -i "$input"
      elif patch --dry-run --batch --reverse --fuzz=0 -p1 -i "$input" >/dev/null 2>&1; then
        echo "Already upstream: $(basename "$input")"
      else
        echo "Pinned ARM64 portability input does not match the source: $input" >&2
        exit 1
      fi
    done < "$root/arm64-inputs/inputs.sha256"
    cp "$root/arm64-inputs/emacs-ARM64.manifest" nt/
    export CFLAGS='-O2 -Wno-incompatible-pointer-types' LDFLAGS=-lpthread
  fi
  cd "$source_dir"
  ./autogen.sh
  cd "$candidate/build"
  if [[ "$architecture" == arm64 ]]; then
    ../source/configure --prefix="$(cygpath -m "$candidate/install")" \
      --host="$triple" --build="$triple" "$@"
  else
    "$source_dir/configure" --prefix="$candidate/install" \
      --host="$triple" --build="$triple" "$@"
  fi
  make -j"$jobs"
  # Windows login names may need domain qualification; numeric ownership is unambiguous.
  LOGNAME=$(id -u) make install
  ;;
*)
  echo "Unknown build stage: $stage" >&2
  exit 1
  ;;
esac
