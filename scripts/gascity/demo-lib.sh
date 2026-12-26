# Sourced by scripts/gascity/home-container, scripts/gascity/system-container
# and scripts/gascity/container-smoke-test: the agent CLIs of the bright-lights demo city and the host state they share
# (~/.claude and ~/.claude.json for Claude Code, ~/.pi for pi).

demo_share_warning='The agents run with --dangerously-skip-permissions and can read and modify the shared host ~/.claude, ~/.claude.json and ~/.pi.'

require_guix() {
    command -v guix >/dev/null 2>&1 || {
        echo "FAIL: guix is not on PATH" >&2
        exit 1
    }
}

# The QEMU arguments for a `guix system vm' launcher: QEMU's default 128 MiB
# is too small for a city, and its aarch64 emulator has no default machine.
vm_qemu_args() {
    case "$(uname -m)" in
        aarch64*) echo "-M virt -cpu max -m 2048" ;;
        *) echo "-m 2048" ;;
    esac
}

demo_usage_environment() {
    cat <<'USAGE'
  GASCITY_DEMO_PROVIDER
                    the agent CLIs of the city: `claude' (the default), `pi',
                    or both, comma-separated; the first is the city's default
                    provider (`claude,pi', `pi,claude')
  GASCITY_DEMO_PORT a supervisor port other than the example's default 18372
  GASCITY_DEMO_NO_SHARE
                    when set, share none of the host's agent state (the CLIs
                    are then not logged in); used by the smoke tests
USAGE
}

# Validate and export GASCITY_DEMO_PROVIDER (the example reads it when it is
# built) and set demo_providers, demo_first_provider, demo_want_claude and
# demo_want_pi.
demo_select_providers() {
    demo_providers=${GASCITY_DEMO_PROVIDER:-claude}
    case "$demo_providers" in
        claude|pi|claude,pi|pi,claude) ;;
        *)
            echo "FAIL: GASCITY_DEMO_PROVIDER must be claude, pi, claude,pi or" \
                 "pi,claude, not '$demo_providers'" >&2
            exit 2
            ;;
    esac
    GASCITY_DEMO_PROVIDER=$demo_providers
    export GASCITY_DEMO_PROVIDER
    demo_first_provider=${demo_providers%%,*}
    demo_want_claude=no
    demo_want_pi=no
    case ",$demo_providers," in *,claude,*) demo_want_claude=yes ;; esac
    case ",$demo_providers," in *,pi,*) demo_want_pi=yes ;; esac
}

# Print the host paths to share, relative to $HOME, one per line followed by
# their kind ("dir" or "file").  Missing paths are skipped with a notice.
demo_shared_paths() {
    if [ -n "${GASCITY_DEMO_NO_SHARE:-}" ]; then
        echo "note: GASCITY_DEMO_NO_SHARE is set; sharing none of the" \
             "host's agent state." >&2
        return 0
    fi
    if [ "$demo_want_claude" = yes ]; then
        if [ -d "$HOME/.claude" ]; then
            echo ".claude dir"
        else
            echo "note: $HOME/.claude not found; claude is not logged in in" \
                 "the demo (log in with claude on the host first)." >&2
        fi
        if [ -f "$HOME/.claude.json" ]; then
            echo ".claude.json file"
        else
            echo "note: $HOME/.claude.json not found; not sharing it." >&2
        fi
    fi
    if [ "$demo_want_pi" = yes ]; then
        if [ -d "$HOME/.pi" ]; then
            echo ".pi dir"
        else
            echo "note: $HOME/.pi not found; pi is not logged in in the demo" \
                 "(run /login in pi on the host first)." >&2
        fi
    fi
}

# The banner's sling command for rig $1.
demo_banner_sling() {
    printf 'gc sling %s/%s "your task"' "$1" "$demo_first_provider"
}

# The --expose argument that gives `guix home container' a /bin.  It has none,
# but gc's bead shim is `#!/bin/sh', and the host's /bin/sh may point at a
# store item outside the container; the bash the supervisor's profile pulls in
# is inside it.
container_bin_expose() {
    printf -- '--expose=%s/bin=/bin\n' \
           "$(guix build bash | grep -E -- '-bash-[0-9.]+$')"
}
