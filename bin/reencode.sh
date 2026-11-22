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



for filename in *.mkv *.mp4; do
    # Bash dumb
    [[ -e "$filename" ]] || continue
    # Don't reprocess things
    [[ "$filename" == *-x264.mkv ]] && continue

    ext="${filename##*.}"
    file="${filename%.*}"
    out="${file}-264.mkv"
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

    length=$(ffprobe -show_entries format=duration -sexagesimal -v quiet -of csv="p=0" "${file}.${ext}")

    echo "$file bit rate is $bitrate; length is $length"

    ffmpeg -hide_banner -loglevel warning -stats -i "${file}.${ext}" -c:v libx264 -preset slow -crf 21 -vf format=yuv420p -c:a aac_at -b:a 192k -c:s copy -map 0 "$out"

    # Just in case?
    original_size=$(stat -f%z "${file}.${ext}")
    new_size=$(stat -f%z "$out")
    if [ "$new_size" -ge "$original_size" ]; then
        echo "Warning: new file is larger than original, removing"
        rm "$out"
    fi


    printf "Finished processing %s\n\n" "$file"
done

echo "All files processed."
