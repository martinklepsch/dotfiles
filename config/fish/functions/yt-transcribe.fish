function yt-transcribe --description "Download low-quality audio from a YouTube URL and transcribe it with MacWhisper (mw)"
    if test (count $argv) -eq 0
        echo "usage: yt-transcribe <youtube-url> [mw transcribe options...]" >&2
        return 1
    end

    set -l url $argv[1]
    set -l mw_opts $argv[2..-1]

    # Work in a temp dir so we don't litter the cwd
    set -l tmpdir (mktemp -d)
    set -l audio "$tmpdir/audio.m4a"

    echo "Downloading low-quality audio from $url ..." >&2
    if not yt-dlp -f "worstaudio/worst" -x --audio-format m4a -o "$tmpdir/audio.%(ext)s" "$url"
        echo "yt-dlp failed" >&2
        rm -rf $tmpdir
        return 1
    end

    if not test -f $audio
        # yt-dlp may have produced a different extension; grab whatever audio file exists
        set audio (command ls $tmpdir/audio.* 2>/dev/null)[1]
    end

    if not test -f "$audio"
        echo "No audio file found after download" >&2
        rm -rf $tmpdir
        return 1
    end

    echo "Transcribing $audio ..." >&2
    set -l transcript (mw transcribe "$audio" $mw_opts)
    set -l status_code $status

    rm -rf $tmpdir

    if test $status_code -ne 0
        echo "mw transcribe failed" >&2
        return $status_code
    end

    set -l outfile (mktemp -t yt-transcribe).txt
    printf '%s\n' $transcript >$outfile
    echo $outfile
end
