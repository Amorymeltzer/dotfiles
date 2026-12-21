#!/usr/bin/env bash
# reencode by Amory Meltzer
# Make smaller but visually pretty-good video files with ffmpeg

# Some helpful reading:
# <https://gist.github.com/arch1t3cht/b5b9552633567fa7658deee5aec60453/>
# <https://jaded-encoding-thaumaturgy.github.io/JET-guide/master/encoding/x264/>
# <https://dev.beandog.org/x264_preset_reference.html>
# <https://trac.ffmpeg.org/wiki/Encode/H.264>

# Some scattered examples:
# ffmpeg -hide_banner -loglevel warning -stats -i "${file}.mkv" -c:v h264_videotoolbox -b:v 3500k -maxrate 5250k -bufsize 7000k -profile:v high -level:v 4.0 -vf format=yuv420p -c:a aac_at -b:a 192k -c:s copy -map 0 "${file}-x264videotoolbox-35.mkv"
# ffmpeg -hide_banner -loglevel warning -stats -i "${file}.mkv" -c:v h264_videotoolbox -q:v 75 -profile:v high -level:v 4.0 -c:a copy -c:s copy -map 0 "${file}-x264videotoolbox-qv75.mkv"
# ffmpeg -hide_banner -loglevel warning -stats -i "${file}.mkv" -c:v hevc_videotoolbox -b:v 3500k -maxrate 5250k -bufsize 7000k -level:v 4.0 -vf format=yuv420p -c:a aac_at -b:a 192k -c:s copy -map 0 "${file}-hevcvideotoolbox-35.mkv"
# ffmpeg -hide_banner -loglevel warning -stats -i "${file}.mkv" -c:v libx265 -preset slow -crf 21 -c:a copy -c:s copy -map 0 "${file}-x265-21-slow.mkv"


# Use DRY_RUN=1 to report what would be skipped or encoded (faster: no interlace
# sampling).  Use DETECT_ONLY=1 to also check the interlacing filter.  Neither
# one encodes anything.  Use FORCE=1 to always reencode something.

# ---- Settings ----
# Pick video codec, e.g.: CODEC=x265 reencode.sh (default: x264)
# Also overridable: CRF, TUNE (animation, grain, etc.)
codec=${CODEC:-x264}
case "$codec" in
    x265) crf=${CRF:-22}; vopts=(-c:v libx265 -preset medium -crf "$crf") ;;
    # I dunno, roughly equivalent
    av1)  crf=${CRF:-24}; vopts=(-c:v libsvtav1 -preset 6 -crf "$crf")
          [[ -n "${SVT_PARAMS:-}" ]] && vopts+=(-svtav1-params "$SVT_PARAMS") ;;
    x264) crf=${CRF:-21}; vopts=(-c:v libx264 -preset slow -crf "$crf") ;;
    *) echo "CODEC must be x264, x265, or av1" >&2; exit 1 ;;
esac
[[ -n "${TUNE:-}" ]] && vopts+=(-tune "$TUNE")

# SVT-AV1 prints its own banner to stderr regardless of loglevel; 1 = errors
# only
export SVT_LOG=${SVT_LOG:-1}

# Audio options
aopts=(-c:a aac_at -b:a 192k)

# ---- Interlace handling ----
# Try to predict and intelligently adjust deinterlace settings
# DEINT=auto by default samples each file with ffmpeg's idet filter, then picks:
#   progressive            -> no filter
#   hard-telecined NTSC    -> inverse telecine (back to true 23.976 fps film)
#   interlaced             -> bwdif deinterlace
#   mixed                  -> bwdif on only the frames flagged interlaced
# Override with DEINT=off|ivtc|bwdif
deint=${DEINT:-auto}

# Sample three 20s chunks; print "tff bff prog rep_neither rep_top rep_bottom"
# (ffmpeg prints more than one idet summary, so counts are summed, not overwritten)
idet_counts() {
    local f=$1 secs=$2 pos
    for pos in 20 50 80; do
        ffmpeg -nostdin -hide_banner -loglevel info -ss $(( secs * pos / 100 )) -t 20 \
            -i "$f" -an -sn -vf idet -f null - 2>&1
    done | awk '
        /Multi frame detection:/ { for (i=1; i<NF; i++) {
            if ($i=="TFF:") t+=$(i+1); if ($i=="BFF:") b+=$(i+1); if ($i=="Progressive:") p+=$(i+1) } }
        /Repeated Fields:/ { for (i=1; i<NF; i++) {
            if ($i=="Neither:") n+=$(i+1); if ($i=="Top:") rt+=$(i+1); if ($i=="Bottom:") rb+=$(i+1) } }
        END { print t+0, b+0, p+0, n+0, rt+0, rb+0 }'
}

# True if a frame rate like 30000/1001 is NTSC (~29.97)
is_ntsc() {
    awk -v r="$1" 'BEGIN { split(r, a, "/"); exit !(a[2] > 0 && a[1]/a[2] > 29.9 && a[1]/a[2] < 30.0) }'
}

# Sets $vf (the -vf filtergraph chain) and $note (a one-line report) for one
# file.  Always does format=yuv420p but sums the results from idet_counts and
# calculates what interlace mode to use based off the results.
choose_vf() {
    local f=$1 secs=$2 t b p n rt rb total ipct rpct order mode fps
    vf=format=yuv420p
    note="interlace: off"
    [[ "$deint" == off ]] && return

    read -r t b p n rt rb <<< "$(idet_counts "$f" "$secs")"
    total=$((t + b + p))
    ipct=$(( total > 0 ? 100 * (t + b) / total : 0 ))
    rpct=$(( 100 * (rt + rb) / (n + rt + rb + 1) ))
    if (( t >= b )); then order=tff; else order=bff; fi
    fps=$(ffprobe -v error -select_streams v:0 -show_entries stream=avg_frame_rate -of csv=p=0 "$f")
    fps=${fps%%,*}

    mode=$deint
    if [[ "$mode" == auto ]]; then
        if   (( total < 100 )); then mode=none                # too little to judge
        elif (( ipct < 5 )); then mode=none                   # progressive
        elif is_ntsc "$fps" && (( rpct >= 20 && rpct <= 50 )); then mode=ivtc   # 3:2 pulldown signature
        elif (( ipct >= 50 )); then mode=bwdif                # interlaced
        else mode=mixed                                       # some interlaced frames
        fi
    fi
    case "$mode" in
        ivtc)  vf="fieldmatch=order=$order:combmatch=full,yadif=deint=interlaced,decimate,format=yuv420p" ;;
        bwdif) vf="bwdif=mode=send_frame:parity=$order,format=yuv420p" ;;
        mixed) vf="bwdif=mode=send_frame:parity=$order:deint=interlaced,format=yuv420p" ;;
    esac
    note="interlace: TFF $t BFF $b prog $p ($ipct% interlaced), repeated fields $rpct%, ${fps:-?} fps -> using $mode"
}

# Indent messages for each file after the initial header
say() { printf '\t%s\n' "$*"; }

# One-line summary of fieldmatch's per-frame "still interlaced" messages (ivtc
# only), trying to tell if ivtc is a bad match.  Plus the first few other ffmpeg
# warnings, limited to first 10.  Args: report file, duration, vf chain
report_warnings() {
    local log=$1 secs=$2 vf=$3 combed frames others line
    if [[ "$vf" == *fieldmatch* ]]; then
        combed=$(grep -c 'still interlaced' "$log")
        frames=$(( (secs + 1) * 30000 / 1001 ))    # ivtc only runs on ~29.97 fps; +1s because secs was truncated
        awk -v c="$combed" -v n="$frames" 'BEGIN { printf "\tivtc: %d of ~%d frames still interlaced after matching (%.1f%%)\n", c, n, (n > 0 ? 100 * c / n : 0) }'
        if (( frames > 0 && combed * 100 >= frames * 5 )); then
            say "Warning: 5% or more still interlaced; ivtc is probably a poor fit, consider DEINT=bwdif for this file"
        fi
    fi
    others=$(grep '^\[' "$log" | grep -vE 'still interlaced|Discarding stream metadata' | head -10)
    if [[ -n "$others" ]]; then
        echo
        while IFS= read -r line; do say "$line"; done <<< "$others"
    fi
}

# Make sure DETECT_ONLY still shows what a real run would be
skip_msg=skipping; [[ -n "${DETECT_ONLY:-}${DRY_RUN:-}" ]] && skip_msg="would skip"

# Skip anything output from this script
own_output='-(x264|x265|av1)(-crf[0-9]+)?\.mkv$'

for filename in *.mkv *.mp4; do
    # Bash dumb
    [[ -e "$filename" ]] || continue
    # Don't reprocess things
    [[ "$filename" =~ $own_output ]] && continue

    file="${filename%.*}"
    out="${file}-${codec}-crf${crf}.mkv"
    tmp="${out}.part"
    printf "Processing %s\n" "$file:"
    if [[ -e "$out" ]]; then
        say "$file: $skip_msg: $out already exists"
        continue
    fi

    bitrate=$(ffprobe -v error -show_entries format=bit_rate -of csv=p=0 "$filename")

    secs=$(ffprobe -v error -show_entries format=duration -of csv=p=0 "$filename")
    secs=${secs%.*}
    [[ "$secs" =~ ^[0-9]+$ ]] || secs=0
    printf -v length '%d:%02d:%02d' $((secs / 3600)) $((secs % 3600 / 60)) $((secs % 60))
    say "Bit rate is $bitrate; length is $length"

    # Determine whether or not to reencode this file.  Start by getting the
    # encoder and codec of the file; if it has an explicit encoder, then skip it
    # as already encoded (unless FORCE).  Then we skip items with a lowish
    # bitrate, but check the codec to put a higher limit on mpeg2video (DVD),
    # since we usually always want to reencode those items.
    vcodec=$(ffprobe -v error -select_streams v:0 -show_entries stream=codec_name -of csv=p=0 "$filename")
    vcodec=${vcodec%%,*}
    venc=$(ffprobe -v error -select_streams v:0 -show_entries stream_tags=ENCODER -of default=nw=1:nk=1 "$filename")

    # Check bitrate to not bother if already low enough, but generally force the
    # mpeg2video format (DVD) to go ahead
    if [[ "$vcodec" == mpeg2video ]]; then min_bitrate=1500000; else min_bitrate=4000000; fi
    skip_reason=""
    # Allow FORCE=1 to override and push through anything already encoded or
    # without meeting the minimum bitrate threshold
    if [[ -z "${FORCE:-}" ]]; then
        # Already encoded with one of these libraries = skip
        if [[ "$venc" == *libx264* || "$venc" == *libx265* || "$venc" == *libsvtav1* ]]; then
            skip_reason="already encoded ($venc)"
        elif [[ "$bitrate" =~ ^[0-9]+$ ]] && (( bitrate < min_bitrate )); then
            skip_reason="likely already compressed ($vcodec at $bitrate bps, floor $min_bitrate)"
        fi
    fi
    if [[ -n "$skip_reason" ]]; then
        say "$file: $skip_msg: $skip_reason"
        continue
    fi

    # Interlace sampling is slightly slow, so DRY_RUN skips it
    if [[ -z "${DRY_RUN:-}" ]]; then
        choose_vf "$filename" "$secs"
        say "$note"
    fi
    if [[ -n "${DRY_RUN:-}${DETECT_ONLY:-}" ]]; then
        say "$file: would encode with $codec crf$crf"
        continue
    fi

    # Write to a .part file so an interrupted run never leaves a
    # believable-looking output.  The terminal gets errors and progress only;
    # FFREPORT sends warnings (including fieldmatch's per-frame "still
    # interlaced") to $log, where report_warnings counts them
    start=$SECONDS
    log=$(mktemp "${TMPDIR:-/tmp}/reencode.XXXXXX")
    if ! FFREPORT="file=$log:level=24" ffmpeg -nostdin -y -hide_banner -loglevel error -stats -i "$filename" "${vopts[@]}" -vf "$vf" "${aopts[@]}" -c:s copy -map 0 -f matroska "$tmp"; then
        say "ffmpeg failed on $filename, skipping" >&2
        rm -f "$tmp" "$log"
        continue
    fi
    report_warnings "$log" "$secs" "$vf"
    rm -f "$log"

    # Just in case?
    original_size=$(stat -f%z "$filename")
    new_size=$(stat -f%z "$tmp")
    if (( new_size >= original_size )); then
        say "Warning: new file is larger than original, removing"
        rm -f "$tmp"
    else
        mv "$tmp" "$out"
        printf "\tFinished %s: %d MB -> %d MB (%d%% of original) in %ds\n\n" "$out" $((original_size / 1048576)) $((new_size / 1048576)) $((100 * new_size / original_size)) $((SECONDS - start))
    fi
done

echo "All files processed."
