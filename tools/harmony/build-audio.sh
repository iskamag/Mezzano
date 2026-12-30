#!/usr/bin/env bash
# Build the mixer and tracker decoder into one WASI reactor. Run in a scratch directory.
set -euo pipefail
mixed=$(realpath "${1:?cl-mixed/lib directory}")
xmp=$(realpath "${2:?libxmp 4.6.3 directory}")
mad=$(realpath "${3:?libmad 0.16.5 directory}")
translator=$(realpath "${4:?wasm2cl executable}")
cc=(clang --target=wasm32-wasip1 --sysroot="${WASI_SYSROOT:-/usr/share/wasi-sysroot}" -O2 -fno-strict-aliasing)
mkdir -p obj mad-inc
sed -e 's/^#cmakedefine FPM_64BIT$/#define FPM_64BIT/' \
    -e 's/^#cmakedefine \(.*\)$/\/* #undef \1 *\//' \
    -e 's/@SIZEOF_INT@/4/g' \
    -e 's/@CMAKE_PROJECT_VERSION_MAJOR@/0/g' \
    -e 's/@CMAKE_PROJECT_VERSION_MINOR@/16/g' \
    -e 's/@CMAKE_PROJECT_VERSION_PATCH@/5/g' \
    -e 's/@MAD_VERSION_EXTRA@/""/g' \
    "$mad/include/mad.h.in" > mad-inc/mad.h
(
  cd "$mixed"
  printf '%s\n' src/*.c src/segments/*.c pffft/pffft{,_common}.c libsamplerate/src/*.c
) | while read -r f; do
  "${cc[@]}" -I"$mixed/src" -I"$mixed/libsamplerate/include" -I"$mixed/pffft" \
    -DMIXED_BUILD=1 -DMIXED_VERSION='"2.4.0"' -DPFFFT_SCALVEC_ENABLED=1 -DNDEBUG \
    -DHAVE_STDBOOL_H -DENABLE_SINC_FAST_CONVERTER -DHAVE_LRINT -DHAVE_LRINTF \
    -DPACKAGE='"libsamplerate"' -DVERSION='"0.2.2"' -c "$mixed/$f" -o "obj/mixed-${f//\//-}.o"
done
for f in virtual format period player read_event misc dataio lfo scan control filter \
  effects flow mixer mix_all load_helpers load filetype hio smix memio rng win32 \
  loaders/{common,itsex,sample,xm_load,mod_load,s3m_load,it_load}; do
  "${cc[@]}" -I"$xmp/include" -I"$xmp/src" -DLIBXMP_CORE_PLAYER -c "$xmp/src/$f.c" -o "obj/xmp-${f//\//-}.o"
done
mad_defs=(-DOPT_SPEED -DHAVE_ASSERT_H -DHAVE_LIMITS_H -DHAVE_SYS_TYPES_H
          -DHAVE_SYS_STAT_H -DHAVE_UNISTD_H -DHAVE_FCNTL_H -DNDEBUG)
for f in bit decoder fixed frame huffman layer12 layer3 stream synth timer version; do
  "${cc[@]}" -Imad-inc -I"$mad/src" "${mad_defs[@]}" -c "$mad/src/$f.c" -o "obj/mad-$f.o"
done
"${cc[@]}" -I"$xmp/include" -DLIBXMP_CORE_PLAYER -c "$(dirname "$0")/duration.c" -o obj/duration.o
"${cc[@]}" -Imad-inc -c "$(dirname "$0")/mp3.c" -o obj/mp3.o
exports=()
for sym in module_duration_ms malloc calloc free memset xmp_create_context xmp_load_module_from_memory xmp_start_player \
  xmp_play_buffer xmp_seek_time xmp_end_player xmp_release_module xmp_free_context \
  mp3_alloc mp3_open_owned mp3_close mp3_sample_rate mp3_channels mp3_frame_count mp3_seek_frame mp3_decode \
  $(llvm-nm --defined-only obj/mixed-*.o | awk '$2=="T" && $3 ~ /^mixed_/ {print $3}'); do
  exports+=("-Wl,--export=$sym")
done
"${cc[@]}" -mexec-model=reactor -Wl,-z,stack-size=1048576 "${exports[@]}" obj/*.o -o audio.wasm
wasm-opt --flatten --coalesce-locals --vacuum audio.wasm -o audio-flat.wasm
"$translator" audio-flat.wasm mezzano-audio-wasm
