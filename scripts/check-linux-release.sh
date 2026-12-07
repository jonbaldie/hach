#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

archive=$1
version=$2
shift 2

if [[ $(getconf GNU_LIBC_VERSION) != 'glibc 2.39' ]]; then
  echo 'Run this check on the Ubuntu 24.04 glibc 2.39 baseline.' >&2
  exit 1
fi

loader=/lib64/ld-linux-x86-64.so.2
caps=$("$@" "$loader" --help)
if ! grep -q 'x86-64-v2 (supported' <<< "$caps" || grep -qE 'x86-64-v[34] \(supported' <<< "$caps"; then
  echo 'Run this check on an x86-64-v2 CPU or emulator, with v3 and v4 unavailable.' >&2
  exit 1
fi

scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
tar -xzf "$archive" -C "$scratch" hach
binary="$scratch/hach"
if [[ ! -f "$binary" || ! -x "$binary" ]]; then
  echo 'The archive must contain an executable hach.' >&2
  exit 1
fi

actual=$("$@" "$binary" --version)
if [[ "$actual" != "hach $version" && "$actual" != "hach $version.0" ]]; then
  printf 'Expected hach %s, got %s\n' "$version" "$actual" >&2
  exit 1
fi

max_glibc=$(readelf --version-info "$binary" | awk '{for (i=2; i<=NF; i++) if ($(i-1)=="Name:" && $i ~ /^GLIBC_[0-9]+\./) print $i}' | sort -V | tail -n1)
if [[ -n "$max_glibc" && $(printf '%s\n' GLIBC_2.39 "$max_glibc" | sort -V | tail -n1) != GLIBC_2.39 ]]; then
  printf 'ELF requires %s; allowed up to GLIBC_2.39.\n' "$max_glibc" >&2
  exit 1
fi
notes=$(readelf --notes "$binary")
if grep -qE 'x86 ISA needed:.*x86-64-v[34]' <<< "$notes"; then
  echo 'ELF requires an ISA above x86-64-v2.' >&2
  exit 1
fi
printf 'PASS Ubuntu 24.04 / x86-64-v2: %s (highest declared glibc requirement: %s)\n' "$actual" "${max_glibc:-none}"
