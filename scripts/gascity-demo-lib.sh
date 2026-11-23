# Shared by scripts/gascity-home-container and scripts/gascity-system-container
# (sourced, not run): which agent CLIs the bright-lights demo city uses and
# which of the host's files they are given.
#
# Both demos hand the agents the host's own agent state, read-write, so that
# an existing login works without further steps:
#
#   ~/.claude, ~/.claude.json    Claude Code
#   ~/.pi                        pi
#
# The agents run without permission prompts (Claude Code with
# --dangerously-skip-permissions) and can read and modify these.

# The one sentence every entry point prints and documents.
demo_share_warning='The agents run with --dangerously-skip-permissions and can read and modify the shared host ~/.claude, ~/.claude.json and ~/.pi.'

# The environment both wrappers document, for their usage texts.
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

# Validate GASCITY_DEMO_PROVIDER (default: claude), export it for the example,
# which reads it when it is built, and set:
#
#   demo_providers       the list, e.g. "claude,pi"
#   demo_first_provider  the city's default provider
#   demo_want_claude, demo_want_pi   yes or no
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

# Print the host paths the selected providers share, one per line, relative
# to $HOME, each followed by its kind: "dir" or "file".  A path that does not
# exist is skipped with a one-line notice; the demo still boots, with that CLI
# not logged in.
demo_shared_paths() {
    # GASCITY_DEMO_NO_SHARE=1 shares nothing: for the smoke tests, which
    # must run the same without any login on the host.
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

# Print the commands of the banner that depend on the providers.  $1 is the
# rig name.
demo_banner_sling() {
    printf 'gc sling %s/%s "your task"' "$1" "$demo_first_provider"
}
