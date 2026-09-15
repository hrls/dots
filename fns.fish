# vim: set sw=3 ts=3:

# mkdir -p ~/.local/share/whisper
# cd ~/.local/share/whisper
# curl -L -O https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v3-turbo.bin

function transcribe
   set -l tmp (mktemp -t whisper).wav
   ffmpeg -loglevel error -y -i $argv[1] -ar 16000 -ac 1 -c:a pcm_s16le $tmp
   whisper-cli -m ~/.local/share/whisper/ggml-large-v3-turbo.bin -l ru -nt -f $tmp
   rm $tmp
end

function gc
   fd '^.DS_Store$' --hidden --no-ignore --one-file-system --exec rm '{}'
end
