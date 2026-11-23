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


# ---- Settings ----
# Pick video codec: CODEC=x265 reencode.sh (default: x264)
# Also overridable: CRF, TUNE (animation, grain, etc.)
codec=${CODEC:-x264}
case "$codec" in
    # I dunno, roughly equivalent
    x265) vopts=(-c:v libx265 -preset medium -crf "${CRF:-23}") ;;
    x264) vopts=(-c:v libx264 -preset slow -crf "${CRF:-21}") ;;
    *) echo "CODEC must be x264 or x265" >&2; exit 1 ;;
esac
[[ -n "${TUNE:-}" ]] && vopts+=(-tune "$TUNE")

# Audio options
aopts=(-c:a aac_at -b:a 192k)

for filename in *.mkv *.mp4; do
    # Bash dumb
    [[ -e "$filename" ]] || continue
    # Don't reprocess things
    [[ "$filename" == *-x26[45].mkv ]] && continue

    file="${filename%.*}"
    out="${file}-${codec}.mkv"
    tmp="${out}.part"
    if [[ -e "$out" ]]; then
        echo "$out already exists, skipping"
        continue
    fi
    printf "\tProcessing %s\n" "$file"

    bitrate=$(ffprobe -v error -show_entries format=bit_rate -of csv=p=0 "$filename")
    if [[ "$bitrate" =~ ^[0-9]+$ ]] && (( bitrate < 4000000 )); then
        echo "$file likely already compressed, bit rate is $bitrate"
        continue
    fi

    length=$(ffprobe -v error -show_entries format=duration -sexagesimal -of csv=p=0 "$filename")
    echo "$file bit rate is $bitrate; length is $length"

    # Write to a .part file so an interrupted run never leaves a believable-looking output
    start=$SECONDS
    if ! ffmpeg -nostdin -y -hide_banner -loglevel warning -stats -i "$filename" "${vopts[@]}" -vf format=yuv420p "${aopts[@]}" -c:s copy -map 0 -f matroska "$tmp"; then
        echo "ffmpeg failed on $filename, skipping" >&2
        rm -f "$tmp"
        continue
    fi

    # Just in case?
    original_size=$(stat -f%z "$filename")
    new_size=$(stat -f%z "$tmp")
    if (( new_size >= original_size )); then
        echo "Warning: new file is larger than original, removing"
        rm -f "$tmp"
    else
        mv "$tmp" "$out"
        printf "Finished %s: %d MB -> %d MB (%d%% of original) in %ds\n\n" "$file" $((original_size / 1048576)) $((new_size / 1048576)) $((100 * new_size / original_size)) $((SECONDS - start))
    fi
done

echo "All files processed."
