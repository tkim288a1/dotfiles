# macOS login environment

# Homebrew
if [[ -x /opt/homebrew/bin/brew ]]; then
    eval "$(/opt/homebrew/bin/brew shellenv)"
elif [[ -x /usr/local/bin/brew ]]; then
    eval "$(/usr/local/bin/brew shellenv)"
fi

# Compiler environment
if (( $+commands[xcrun] )); then
    if sdk_path=$(xcrun --sdk macosx --show-sdk-path 2>/dev/null); then
        export SDKROOT="$sdk_path"
        export LIBRARY_PATH="${LIBRARY_PATH:+$LIBRARY_PATH:}$SDKROOT/usr/lib"
    fi
    unset sdk_path
fi
