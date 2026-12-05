# T3 text generation uses `codex exec` with host temporary files. The Codex
# profile has a private /tmp, so these files need explicit mounts at their
# original paths for the schema reader and final-response writer.
codex_file_mount() {
    codex_file_mode=$1
    codex_file_path=$2
    [ -n "$codex_file_path" ] || {
        printf '%s\n' 'Codex file option requires a nonempty path.' >&2
        return 1
    }
    case "$codex_file_path" in
        /*) ;;
        *) codex_file_path="$(pwd -P)/$codex_file_path" ;;
    esac
    case "$codex_file_path" in
        *=*)
            printf '%s\n' 'Codex file path cannot contain = in a Guix mount argument.' >&2
            return 1 ;;
    esac
    if [ "$codex_file_mode" = share ] && [ ! -e "$codex_file_path" ]; then
        (umask 077; set -C; : > "$codex_file_path") || return 1
    fi
    if [ ! -f "$codex_file_path" ] || [ ! -r "$codex_file_path" ]; then
        printf '%s\n' 'Codex file option must name a readable regular file.' >&2
        return 1
    fi
    printf -- '--%s=%s\n' "$codex_file_mode" "$codex_file_path"
}

codex_prepare_file_mounts() {
    codex_schema_mount=
    codex_output_mount=
    [ "${1-}" = exec ] || return 0
    shift
    while [ "$#" -gt 0 ]; do
        case "$1" in
            --) break ;;
            --output-schema|--output-last-message|-o)
                codex_file_option=$1
                [ "$#" -ge 2 ] || {
                    printf '%s\n' "Missing path for $1." >&2
                    return 1
                }
                codex_file_value=$2
                shift ;;
            --output-schema=*|--output-last-message=*)
                codex_file_option=${1%%=*}
                codex_file_value=${1#*=} ;;
            *) shift; continue ;;
        esac
        case "$codex_file_option" in
            --output-schema)
                codex_schema_mount=$(codex_file_mount expose "$codex_file_value") || return 1 ;;
            --output-last-message|-o)
                codex_output_mount=$(codex_file_mount share "$codex_file_value") || return 1 ;;
        esac
        shift
    done
}
