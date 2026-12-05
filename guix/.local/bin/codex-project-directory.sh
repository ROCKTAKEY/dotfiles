# Guix derives its mounts from cwd; T3 account operations use its server cwd.
# https://github.com/pingdotgg/t3code/commit/de343914273eceb852a1d1d739cd1d38df7796ee
codex_select_project_directory() {
    codex_project_path=${CODEX_PROJECT_DIRECTORY-$(pwd -P)}
    case "$codex_project_path" in
        /*) ;;
        *) printf '%s\n' 'Set CODEX_PROJECT_DIRECTORY to an existing absolute project directory.' >&2; return 1 ;;
    esac
    codex_project_path=$(CDPATH= cd -P -- "$codex_project_path" && pwd -P) || {
        printf '%s\n' 'Cannot open CODEX_PROJECT_DIRECTORY; refusing to start Guix.' >&2
        return 1
    }
    codex_host_home=$(CDPATH= cd -P -- "$HOME" && pwd -P) || return 1
    case "$codex_host_home/" in
        "$codex_project_path/") ;;
        "$codex_project_path/"*)
            printf '%s\n' 'Refusing to share an ancestor of HOME. Set CODEX_PROJECT_DIRECTORY to a project directory.' >&2
            return 1 ;;
    esac
    if [ "$codex_project_path" = / ]; then
        printf '%s\n' 'Refusing to share /. Set CODEX_PROJECT_DIRECTORY to a project directory.' >&2
        return 1
    fi
    CDPATH= cd -P -- "$codex_project_path"
}
codex_select_project_directory || exit 1
unset codex_project_path codex_host_home
