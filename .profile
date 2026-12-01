# Locale

# Print name of a UTF-8 locale as spelled on the system.
utf8_locale() {
    LC_ALL=C locale -a | grep -iE "^$1\.utf-?8\$" | head -n 1
}

LANG="$(utf8_locale en_US)"
LANG="${LANG:-$(utf8_locale C)}"
export LANG="${LANG:-C}"

export LANGUAGE="$LANG"
export LC_COLLATE="$LANG"
export LC_CTYPE="$LANG"
export LC_IDENTIFICATION="$LANG"
export LC_NUMERIC="$LANG"
export LC_MESSAGES="$LANG"

unset LC_ALL

LC_TIME="$(utf8_locale sv_SE)"
export LC_TIME="${LC_TIME:-$LANG}"

export LC_ADDRESS="$LC_TIME"
export LC_MEASUREMENT="$LC_TIME"
export LC_MONETARY="$LC_TIME"
export LC_NAME="$LC_TIME"
export LC_PAPER="$LC_TIME"
export LC_TELEPHONE="$LC_TIME"


# Path
for d in $HOME/.local/bin $HOME/.local/opt/*/bin; do
    case ":$PATH:" in
        *":$d:"*) continue ;;
    esac

    if [ -d "$d" ]; then
        PATH="$d${PATH:+:$PATH}"
    fi
done

# nano as default terminal editor
export EDITOR='nano'

# Use less with -R (show ANSI colour)
export PAGER='less -R'
