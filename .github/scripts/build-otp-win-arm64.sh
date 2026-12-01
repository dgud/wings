#!/bin/bash
#
# Build Erlang/OTP for Windows arm64 inside WSL1 on a windows-11-arm
# runner. Expects in the current directory:
#   otp/        OTP source tree (native NTFS extract of the GitHub tarball)
#   wxWidgets/  built by build-otp-win-arm64-deps.ps1
# and OpenSSL in C:\OpenSSL-Win64. Leaves otp/release/win32 in
# ./otp-release, *before* Install.exe has run (erl.ini holds absolute
# paths, so the consumer runs Install.exe -s after unpacking).
#
# The OTP cache key hashes this file: any change here rebuilds OTP.

set -eo pipefail

WXDIR="$PWD/wxWidgets"
cd otp
export ERL_TOP=$(pwd)
export MAKEFLAGS=-j$(($(nproc) + 2))
export ERLC_USE_SERVER=true
export ERTS_SKIP_DEPEND=true
echo "nproc=$(nproc) MAKEFLAGS=$MAKEFLAGS"

eval $(./otp_build env_win32 arm64)
./otp_build configure --with-wxdir="$WXDIR" \
    --with-ssl=/mnt/c/OpenSSL-Win64 --disable-dynamic-ssl-lib

# Workaround: with ERTS_SKIP_DEPEND=true erl_interface never runs its
# 'erts' target (only 'depend' does), so erl_md5.{c,h} are missing in a
# clean source tree. OTP's own CI gets them from its pack tarball.
mkdir -p lib/erl_interface/src/erts
cp erts/emulator/beam/erl_md5.c erts/emulator/beam/erl_md5.h lib/erl_interface/src/erts/

./otp_build boot -a
./bin/win32/erl.exe -noshell -eval 'io:format("~s~n~p~n", [erlang:system_info(system_version), erlang:system_info(system_architecture)]), halt().'
./otp_build release -a
test -f release/win32/Install.exe
cp -r release/win32 ../otp-release
