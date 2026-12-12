# Tide's two-line layout and palette, rendered by Powerlevel10k.
() {
  emulate -L zsh
  setopt extended_glob
  unset -m 'POWERLEVEL9K_*'

  typeset -g POWERLEVEL9K_MODE=nerdfont-v3
  typeset -g POWERLEVEL9K_DISABLE_CONFIGURATION_WIZARD=true
  typeset -g POWERLEVEL9K_DISABLE_HOT_RELOAD=true
  typeset -g POWERLEVEL9K_INSTANT_PROMPT=off
  typeset -g POWERLEVEL9K_TRANSIENT_PROMPT=off
  typeset -g POWERLEVEL9K_LEFT_PROMPT_ELEMENTS=(context dir vcs newline prompt_char)
  typeset -g POWERLEVEL9K_RIGHT_PROMPT_ELEMENTS=(
    command_execution_time background_jobs direnv node_version virtualenv tide_python
    rust_version java_version php_version tide_pulumi tide_ruby go_version
    gcloud kubecontext tide_container terraform aws nix_shell
    tide_crystal tide_elixir tide_zig newline
  )

  # Let the renderer own the first-row gap, including an empty right side.
  typeset -g POWERLEVEL9K_BACKGROUND=
  typeset -g POWERLEVEL9K_{LEFT,RIGHT}_{LEFT,RIGHT}_WHITESPACE=
  typeset -g POWERLEVEL9K_{LEFT,RIGHT}_SUBSEGMENT_SEPARATOR=' '
  typeset -g POWERLEVEL9K_{LEFT,RIGHT}_SEGMENT_SEPARATOR=
  typeset -g POWERLEVEL9K_LEFT_PROMPT_FIRST_SEGMENT_START_SYMBOL=
  typeset -g POWERLEVEL9K_RIGHT_PROMPT_LAST_SEGMENT_END_SYMBOL=
  typeset -g POWERLEVEL9K_LEFT_PROMPT_LAST_SEGMENT_END_SYMBOL=' '
  typeset -g POWERLEVEL9K_RIGHT_PROMPT_FIRST_SEGMENT_START_SYMBOL=' '
  typeset -g POWERLEVEL9K_EMPTY_LINE_LEFT_PROMPT_FIRST_SEGMENT_END_SYMBOL='%{%}'
  typeset -g POWERLEVEL9K_EMPTY_LINE_RIGHT_PROMPT_FIRST_SEGMENT_START_SYMBOL='%{%}'
  typeset -g POWERLEVEL9K_MULTILINE_FIRST_PROMPT_PREFIX=
  typeset -g POWERLEVEL9K_MULTILINE_FIRST_PROMPT_SUFFIX=
  typeset -g POWERLEVEL9K_MULTILINE_NEWLINE_PROMPT_{PREFIX,SUFFIX}=
  typeset -g POWERLEVEL9K_MULTILINE_LAST_PROMPT_{PREFIX,SUFFIX}=
  typeset -g POWERLEVEL9K_MULTILINE_FIRST_PROMPT_GAP_CHAR='─'
  typeset -g POWERLEVEL9K_MULTILINE_FIRST_PROMPT_GAP_FOREGROUND=8
  typeset -g POWERLEVEL9K_PROMPT_ADD_NEWLINE=false
  typeset -g POWERLEVEL9K_SHOW_RULER=false

  typeset -g POWERLEVEL9K_VISUAL_IDENTIFIER_EXPANSION='${P9K_VISUAL_IDENTIFIER// }'
  typeset -g POWERLEVEL9K_ICON_BEFORE_CONTENT=true
  typeset -g POWERLEVEL9K_CONTEXT_VISUAL_IDENTIFIER_EXPANSION=
  typeset -g POWERLEVEL9K_CONTEXT_FOREGROUND=242
  typeset -g POWERLEVEL9K_CONTEXT_TEMPLATE='%n%F{242}@%m'
  typeset -g POWERLEVEL9K_CONTEXT_ROOT_TEMPLATE='%f%n%F{242}@%m'
  typeset -g POWERLEVEL9K_CONTEXT_{DEFAULT,SUDO}_{CONTENT,VISUAL_IDENTIFIER}_EXPANSION=

  typeset -g POWERLEVEL9K_DIR_FOREGROUND='#0087af'
  typeset -g POWERLEVEL9K_DIR_SHORTENED_FOREGROUND='#8787af'
  typeset -g POWERLEVEL9K_DIR_ANCHOR_FOREGROUND='#00afff'
  typeset -g POWERLEVEL9K_DIR_ANCHOR_BOLD=true
  typeset -g POWERLEVEL9K_SHORTEN_STRATEGY=truncate_to_unique
  typeset -g POWERLEVEL9K_SHORTEN_DELIMITER=
  typeset -g POWERLEVEL9K_SHORTEN_DIR_LENGTH=1
  typeset -g POWERLEVEL9K_DIR_MAX_LENGTH=
  typeset -g POWERLEVEL9K_DIR_TRUNCATE_BEFORE_MARKER=false
  typeset -g POWERLEVEL9K_DIR_HYPERLINK=false
  typeset -g POWERLEVEL9K_DIR_SHOW_WRITABLE=v3
  typeset -g POWERLEVEL9K_DIR_CLASSES=('*' DEFAULT '')
  typeset -g POWERLEVEL9K_DIR_VISUAL_IDENTIFIER_EXPANSION=
  typeset -g POWERLEVEL9K_DIR_DEFAULT_NOT_WRITABLE_VISUAL_IDENTIFIER_EXPANSION=''
  typeset -g POWERLEVEL9K_LOCK_ICON=''
  local -a anchors=(
    .bzr .citc .git .hg .node-version .python-version .ruby-version
    .shorten_folder_marker .svn .terraform Cargo.toml composer.json CVS
    go.mod package.json build.zig
  )
  typeset -g POWERLEVEL9K_SHORTEN_FOLDER_MARKER="(${(j:|:)anchors})"

  typeset -g POWERLEVEL9K_PROMPT_CHAR_OK_{VIINS,VICMD,VIVIS,VIOWR}_FOREGROUND='#dc5bfc'
  typeset -g POWERLEVEL9K_PROMPT_CHAR_ERROR_{VIINS,VICMD,VIVIS,VIOWR}_FOREGROUND='#e06c75'
  typeset -g POWERLEVEL9K_PROMPT_CHAR_{OK,ERROR}_{VIINS,VICMD,VIVIS,VIOWR}_CONTENT_EXPANSION='${_tide_prompt_character}'
  typeset -g POWERLEVEL9K_PROMPT_CHAR_LEFT_PROMPT_LAST_SEGMENT_END_SYMBOL=
  typeset -g POWERLEVEL9K_PROMPT_CHAR_LEFT_PROMPT_FIRST_SEGMENT_START_SYMBOL=

  typeset -g POWERLEVEL9K_VCS_BACKENDS=(git)
  typeset -g POWERLEVEL9K_VCS_DISABLE_GITSTATUS_FORMATTING=true
  typeset -g POWERLEVEL9K_VCS_CONTENT_EXPANSION='${$((prompt_tide_git()))+${_tide_git_format}}'
  typeset -g POWERLEVEL9K_VCS_LOADING_CONTENT_EXPANSION=$POWERLEVEL9K_VCS_CONTENT_EXPANSION
  typeset -g POWERLEVEL9K_VCS_VISUAL_IDENTIFIER_EXPANSION=
  typeset -g POWERLEVEL9K_VCS_MAX_INDEX_SIZE_DIRTY=-1
  typeset -g POWERLEVEL9K_VCS_{STAGED,UNSTAGED,UNTRACKED,CONFLICTED,COMMITS_AHEAD,COMMITS_BEHIND}_MAX_NUM=-1

  typeset -g POWERLEVEL9K_COMMAND_EXECUTION_TIME_THRESHOLD=3
  typeset -g POWERLEVEL9K_COMMAND_EXECUTION_TIME_PRECISION=0
  typeset -g POWERLEVEL9K_COMMAND_EXECUTION_TIME_FORMAT='d h m s'
  typeset -g POWERLEVEL9K_COMMAND_EXECUTION_TIME_VISUAL_IDENTIFIER_EXPANSION=
  typeset -g POWERLEVEL9K_BACKGROUND_JOBS_VERBOSE=true
  typeset -g POWERLEVEL9K_BACKGROUND_JOBS_VERBOSE_ALWAYS=true
  typeset -g POWERLEVEL9K_BACKGROUND_JOBS_CONTENT_EXPANSION='${${${P9K_CONTENT:#?}:#??}:#???}'
  typeset -g POWERLEVEL9K_NODE_VERSION_PROJECT_ONLY=true
  typeset -g POWERLEVEL9K_VIRTUALENV_SHOW_PYTHON_VERSION=false
  typeset -g POWERLEVEL9K_VIRTUALENV_GENERIC_NAMES=()
  typeset -g POWERLEVEL9K_VIRTUALENV_{LEFT,RIGHT}_DELIMITER=
  typeset -g POWERLEVEL9K_JAVA_VERSION_PROJECT_ONLY=true
  typeset -g POWERLEVEL9K_JAVA_VERSION_FULL=false
  typeset -g POWERLEVEL9K_PHP_VERSION_PROJECT_ONLY=true
  typeset -g POWERLEVEL9K_GO_VERSION_PROJECT_ONLY=true

  local segment color icon
  for segment color icon in \
    COMMAND_EXECUTION_TIME '#87875f' '' \
    BACKGROUND_JOBS '#5faf00' '' \
    DIRENV '#d7af00' '▼' \
    NODE_VERSION '#44883e' '' \
    VIRTUALENV '#00afaf' '󰌠' \
    RUST_VERSION '#f74c00' '' \
    JAVA_VERSION '#ed8b00' '' \
    PHP_VERSION '#617cbe' '' \
    GO_VERSION '#00acd7' '' \
    GCLOUD '#4285f4' '󰊭' \
    KUBECONTEXT '#326ce5' '󱃾' \
    TERRAFORM '#844fba' '󱁢' \
    AWS '#ff9900' '' \
    NIX_SHELL '#7ebae4' ''; do
    typeset -g "POWERLEVEL9K_${segment}_FOREGROUND=$color"
    typeset -g "POWERLEVEL9K_${segment}_VISUAL_IDENTIFIER_EXPANSION=$icon"
  done
  typeset -g POWERLEVEL9K_DIRENV_CONTENT_EXPANSION='${${DIRENV_DIR#-}:t}'
}

# prompt_tide_git formats the status supplied by Powerlevel10k's Git backend.
prompt_tide_git() {
  emulate -L zsh
  if [[ -n $P9K_CONTENT ]]; then
    typeset -g _tide_git_format=$P9K_CONTENT
    return 0
  fi
  local branch=${(V)VCS_STATUS_LOCAL_BRANCH}
  if [[ -z $branch ]]; then
    if [[ -n $VCS_STATUS_TAG ]]; then
      branch="#${(V)VCS_STATUS_TAG}"
    else
      branch=${VCS_STATUS_COMMIT[1,7]}
    fi
  fi
  case $VCS_STATUS_ACTION in
    merge) branch+='|MERGING' ;;
    rebase*) branch+='|REBASE' ;;
    cherry-pick) branch+='|CHERRY-PICK' ;;
    revert) branch+='|REVERTING' ;;
    bisect) branch+='|BISECT' ;;
  esac
  local result="%F{#d1a166}${branch//\%/%%}"
  if [[ -n $VCS_STATUS_REMOTE_BRANCH &&
        $VCS_STATUS_REMOTE_BRANCH != "$VCS_STATUS_LOCAL_BRANCH" ]]; then
    local tracking=${(V)VCS_STATUS_REMOTE_BRANCH}
    result+="%f:%F{#d1a166}${tracking//\%/%%}"
  fi
  (( VCS_STATUS_NUM_CONFLICTED )) && result+=" %F{#ff0000}~${VCS_STATUS_NUM_CONFLICTED}"
  (( VCS_STATUS_NUM_STAGED )) && result+=" %F{#d7af00}+${VCS_STATUS_NUM_STAGED}"
  (( VCS_STATUS_NUM_UNSTAGED )) && result+=" %F{#d7af00}!${VCS_STATUS_NUM_UNSTAGED}"
  (( VCS_STATUS_NUM_UNTRACKED )) && result+=" %F{#00afff}?${VCS_STATUS_NUM_UNTRACKED}"
  (( VCS_STATUS_COMMITS_AHEAD )) && result+=" %F{#56b6c2}⇡${VCS_STATUS_COMMITS_AHEAD}"
  (( VCS_STATUS_COMMITS_BEHIND )) && result+=" %F{#56b6c2}⇣${VCS_STATUS_COMMITS_BEHIND}"
  (( VCS_STATUS_STASHES )) && result+=" %F{#56b6c2}*${VCS_STATUS_STASHES}"
  typeset -g _tide_git_format="${result}%f"
  return 0
}
functions -M prompt_tide_git 0 0

# These file-based context segments have no corresponding native segment.
prompt_tide_tool() {
  emulate -L zsh
  local tool=$1 color=$2 icon=$3 version_file=$4 fallback=$5
  shift 5
  local version='' dir=$PWD line marker
  if [[ -n $version_file && -r $version_file ]]; then
    IFS= read -r version < "$version_file"
  elif [[ $tool == ruby && -n $RUBY_VERSION ]]; then
    version=$RUBY_VERSION
  fi
  while [[ -z $version ]]; do
    if [[ -r $dir/.tool-versions ]]; then
      while IFS= read -r line; do
        [[ $line == "$tool "* ]] || continue
        version=${${line#* }%% *}
        break
      done < "$dir/.tool-versions"
      break
    fi
    [[ -e $dir/.git || $dir == / ]] && break
    dir=${dir:h}
  done
  if [[ -z $version ]]; then
    for marker in "$@"; do
      [[ -f $marker ]] && { version=$fallback; break; }
    done
  fi
  [[ -n $version ]] || return 0
  version=${(V)version}
  p10k segment -b '' -f "$color" -i "$icon" -t "${version//\%/%%}"
}

prompt_tide_ruby() {
  prompt_tide_tool ruby '#b31209' '' .ruby-version ruby Gemfile
}

prompt_tide_python() {
  emulate -L zsh
  [[ -z $VIRTUAL_ENV ]] || return 0
  local version=${CONDA_DEFAULT_ENV:-${POETRY_ACTIVE:+poetry}}
  local dir=$PWD fallback='' line
  while [[ -z $version ]]; do
    if [[ -r $dir/.python-version ]]; then
      IFS= read -r version < "$dir/.python-version"
      break
    fi
    [[ -n $fallback || ! -r $dir/.tool-versions ]] || fallback=$dir/.tool-versions
    [[ -e $dir/.git || $dir == / ]] && break
    dir=${dir:h}
  done
  if [[ -z $version && -n $fallback ]]; then
    while IFS= read -r line; do
      [[ $line == 'python '* ]] || continue
      version=${${line#* }%% *}
      break
    done < "$fallback"
  fi
  [[ -n $version ]] || return 0
  version=${(V)version}
  p10k segment -b '' -f '#00afaf' -i '󰌠' -t "${version//\%/%%}"
}

prompt_tide_crystal() {
  prompt_tide_tool crystal '#ffffff' '' '' cr shard.yml shard.lock
}

prompt_tide_elixir() {
  prompt_tide_tool elixir '#4e2a8e' '' '' ex mix.exs mix.lock
}

prompt_tide_zig() {
  prompt_tide_tool zig '#f7a41d' '' .zigversion zig build.zig build.zig.zon
}

prompt_tide_pulumi() {
  emulate -L zsh
  local project='' line
  if [[ -r Pulumi.yaml ]]; then
    while IFS= read -r line; do
      [[ $line == name:* ]] || continue
      project=${${line#name:}//[[:space:]\'\"]/}
      break
    done < Pulumi.yaml
  else
    local -a configs=(Pulumi.*.yaml(N))
    (( $#configs )) && project=pulumi
  fi
  [[ -n $project ]] || return 0
  [[ -z $PULUMI_STACK ]] || project+=":$PULUMI_STACK"
  project=${(V)project}
  p10k segment -b '' -f '#f7bf2a' -i '' -t "${project//\%/%%}"
}

prompt_tide_container() {
  emulate -L zsh
  local kind=''
  if [[ -n $WSL_DISTRO_NAME ]]; then
    kind=$WSL_DISTRO_NAME
  elif [[ -n $SNAP ]]; then
    kind=snap
  elif [[ -f /.dockerenv ]]; then
    kind=docker
  elif [[ -f /run/.containerenv ]]; then
    kind=podman
  elif [[ -f /proc/sys/fs/binfmt_misc/WSLInterop ]]; then
    kind=wsl
  elif [[ -f /.flatpak-info ]]; then
    kind=flatpak
  elif [[ -r /run/systemd/container ]]; then
    IFS= read -r kind < /run/systemd/container
    kind=${kind:-container}
  fi
  [[ -n $kind ]] || return 0
  kind=${(V)kind}
  p10k segment -b '' -f '#ff00ff' -i '󰆧' -t "${kind//\%/%%}"
}

# Helix shares the main keymap across modes; only its mode changes need redraw.
typeset -g _tide_prompt_character=''
prompt_tide_mode_redraw() {
  local character='' # 󰅂
  case ${ZHM_MODE:-${KEYMAP:-main}} in
    normal|vicmd) character='' ;; # 󰅁
    select|visual|vivis|vivli) character='▼' ;;
    replace|replace_one) character='▲' ;;
  esac
  [[ $character == $_tide_prompt_character ]] && return 0
  typeset -g _tide_prompt_character=$character
  zle reset-prompt
}

autoload -Uz add-zle-hook-widget
add-zle-hook-widget -d line-pre-redraw prompt_tide_mode_redraw 2>/dev/null
add-zle-hook-widget line-pre-redraw prompt_tide_mode_redraw
(( ! $+functions[p10k] )) || p10k reload
