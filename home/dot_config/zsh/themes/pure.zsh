# https://github.com/sindresorhus/pure

zstyle :prompt:pure:prompt:success color '#dc5bfc'
zstyle :prompt:pure:prompt:error color '#e06c75'
zstyle :prompt:pure:path color '#0087AF'

# Helix changes the main keymap's alias rather than entering Pure's vicmd.
if [[ -z $INSIDE_EMACS && -n ${ZHM_MODE-} ]]; then
  function prompt_pure_helix_mode {
    local PURE_PROMPT_SYMBOL=${PURE_PROMPT_SYMBOL:-❯}
    case $ZHM_MODE in
      normal|select) PURE_PROMPT_SYMBOL=${PURE_PROMPT_VICMD_SYMBOL:-❮} ;;
    esac

    local previous_symbol=$prompt_pure_state[prompt]
    prompt_pure_reset_prompt_symbol
    if [[ $prompt_pure_state[prompt] != "$previous_symbol" ]]; then
      prompt_pure_reset_prompt
    fi
  }

  autoload -Uz add-zle-hook-widget
  add-zle-hook-widget line-pre-redraw prompt_pure_helix_mode
fi

# PURE_PROMPT_SYMBOL=''
# PURE_PROMPT_VICMD_SYMBOL=''

# PURE_GIT_DOWN_ARROW=''
# PURE_GIT_UP_ARROW=''
