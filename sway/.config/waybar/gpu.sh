# Prefer the GPU with the most VRAM. Some NVIDIA fields can be "N/A".
consider_gpu() {
    case "$1:$2:$3" in
        *[!0-9:]*|:*|*::*|*:) return ;;
    esac
    if [ "$3" -ge "$total" ]; then
        busy=$1 used=$2 total=$3
    fi
}

sample_gpu() {
    total=0
    for device in /sys/class/drm/card[0-9]*/device; do
        [ -r "$device/gpu_busy_percent" ] || continue
        read -r load < "$device/gpu_busy_percent" || continue
        read -r used_bytes < "$device/mem_info_vram_used" || continue
        read -r total_bytes < "$device/mem_info_vram_total" || continue
        consider_gpu "$load" "$((used_bytes / 1048576))" "$((total_bytes / 1048576))"
    done

    if command -v nvidia-smi >/dev/null; then
        # Keep the loop in this shell so the selected GPU survives it.
        while IFS=', ' read -r load used_mib total_mib; do
            consider_gpu "$load" "$used_mib" "$total_mib"
        done <<STATS
$(nvidia-smi --query-gpu=utilization.gpu,memory.used,memory.total --format=csv,noheader,nounits 2>/dev/null)
STATS
    fi

    if [ "$total" -eq 0 ]; then
        printf '%s\n' '{"text":""}'
        return
    fi

    case "$busy" in
        ?) digits=single ;;
        ??) digits=double ;;
        *) digits=triple ;;
    esac
    vram=$(((used * 100 + total / 2) / total))
    printf '{"text":"%s%%   %s%%","class":"%s-digit","tooltip":"GPU %s%%\\nVRAM %s / %s MiB"}\n' \
        "$busy" "$vram" "$digits" "$busy" "$used" "$total"
}

while :; do
    sample_gpu || exit 1
    sleep 2 || exit 1
done
