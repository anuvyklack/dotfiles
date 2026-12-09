# Tide's lean layout and palette, using the local zline prompt engine.
zline preset lean --icons --no-transient --frame none --connect solid \
  --connect-color 8 --rprompt-line 1 --no-title

# prompt_tide_path colors zline's escaped path after responsive shortening.
prompt_tide_path() {
  emulate -L zsh
  local displayed="$1" raw
  _zline_tilde_path "$PWD"
  raw="$REPLY"
  [[ -w "$PWD" ]] || _zline_ret_icon=''
  if [[ "$displayed" == / ]]; then
    REPLY='%B%F{#00afff}/%f%b'
    return 0
  fi
  local -a parts=("${(@s:/:)displayed}")
  local -a originals=("${(@s:/:)raw}")
  local -a markers=(.bzr .citc .git .hg .node-version .python-version
    .ruby-version .shorten_folder_marker .svn .terraform Cargo.toml
    composer.json CVS go.mod package.json build.zig)
  local current="" part marker color
  local -i i
  REPLY=""
  for (( i = 1; i <= ${#parts}; ++i )); do
    part="${parts[i]}"
    current+="${originals[i]}/"
    color='#0087af'
    if [[ "$part" == '...' || "$part" != "${originals[i]//\%/%%}" ]]; then
      color='#8787af'
    fi
    # The last component and project roots are Tide's bold anchors.
    if (( i == ${#parts} )); then
      color='#00afff'
    elif (( ${#parts} == ${#originals} )); then
      for marker in "${markers[@]}"; do
        if [[ -e "${current/#\~/$HOME}$marker" ]]; then
          color='#00afff'
          break
        fi
      done
    fi
    [[ "$color" == '#00afff' ]] && REPLY+='%B'
    REPLY+="%F{$color}$part%f%b"
    (( i < ${#parts} )) && REPLY+='%F{#0087af}/%f'
  done
}

# prompt_tide_jobs shows the count only at Tide's 1000-job threshold.
prompt_tide_jobs() {
  REPLY=''
  (( $1 >= 1000 )) && REPLY="$1"
  return 0
}

# prompt_tide_git colors the branch and status badges supplied by zline.
prompt_tide_git() {
  emulate -L zsh
  local -a fields=("${(@s: :)1}")
  local field color
  REPLY="%F{#d1a166}${fields[1]}%f"
  for field in "${fields[@]:1}"; do
    case "$field" in
      ⇣*|⇡*|\**) color='#56b6c2' ;;
      '~'*) color='#ff0000' ;;
      +*|!*) color='#d7af00' ;;
      \?*) color='#00afff' ;;
      *) color='#ff0000' ;;
    esac
    REPLY+=" %F{$color}$field%f"
  done
}

# prompt_tide_user_host keeps the hostname grey, including in root shells.
prompt_tide_user_host() {
  local hostname_prefix='%F{242}@'
  REPLY="${1/@/$hostname_prefix}"
}

# zline_segment_prompt_char selects Tide's character for the editing mode.
# Helix exposes ZHM_MODE because its modes share Zsh's main keymap.
# The prompt_char segment name keeps the character visible at narrow widths.
zline_segment_prompt_char() {
  _zline_ret_content=''
  case "${ZHM_MODE:-${KEYMAP:-${_zline_vi_mode:-main}}}" in
    normal|vicmd) _zline_ret_content='' ;;
    select|visual) _zline_ret_content='▼' ;; # 
    replace|replace_one) _zline_ret_content='▲' ;; # 
  esac
  _zline_ret_fg='#dc5bfc'
  (( _zline_last_exit_code )) && _zline_ret_fg='#e06c75'
  _zline_ret_bg=none
  _zline_ret_icon=''
}

zline_left=(
  user_host --color 242 --ssh-color 242 --root-color default
            --icon '' --format prompt_tide_user_host
  dir --color '#0087af' --readonly-color '#0087af'
      --icon '' --format prompt_tide_path
  git --color '#d1a166' --icon '' --conflict-icon '~'
      --stash-icon '*' --format prompt_tide_git
  newline
  prompt_char
)

zline_right=(
  exec_time --min 3 --precision 0 --color '#87875f' --icon ''
  jobs --color '#5faf00' --icon '' --format prompt_tide_jobs
  direnv --color '#d7af00' --icon '▼'
  node --color '#44883e' --icon ''
  venv --color '#00afaf' --icon '󰌠'
  rust --color '#f74c00' --icon ''
  java --color '#ed8b00' --icon ''
  php --color '#617cbe' --icon ''
  pulumi --color '#f7bf2a' --icon ''
  ruby --color '#b31209' --icon ''
  golang --color '#00acd7' --icon ''
  gcp --color '#4285f4' --icon '󰊭'
  k8s --color '#326ce5' --icon '󱃾'
  container --color '#ff00ff' --icon '󰆧'
  terraform --color '#844fba' --icon '󱁢'
  aws --color '#ff9900' --icon ''
  nix_shell --color '#7ebae4' --icon ''
  crystal --color '#ffffff' --icon ''
  elixir --color '#4e2a8e' --icon ''
  zig --color '#f7a41d' --icon ''
)

# Leave cursor styling to Helix (and to Emacs inside its terminals).
_zline_vi_cursor=0

# prompt_tide_divider keeps a one-column right margin on the top row.
# With active right-hand segments, it shortens zline's ruler to make room.
# Otherwise it draws the ruler itself because zline requires a right segment.
prompt_tide_divider() {
  emulate -L zsh
  local body="${PROMPT#"$_zline_prompt_gap"}"
  local top="${body%%$'\n'*}"
  [[ "$body" == *$'\n'* ]] || return 0
  if (( _zline_right_active )); then
    [[ -z "$RPROMPT" && "$top" == *'%F{8}─'* ]] || return 0
    local ruler_start='%F{8}─' ruler_color='%F{8}'
    top="${top/"$ruler_start"/"$ruler_color"}"
    PROMPT="${_zline_prompt_gap}${top} "$'\n'"${body#*$'\n'}"
    return 0
  fi
  _zline_visual_len "$top"
  local -i remaining=$(( COLUMNS - REPLY - 2 ))
  (( remaining > 0 )) || return 0
  local divider="${(l:remaining::─:)}"
  PROMPT="${_zline_prompt_gap}${top} %F{8}${divider}%f "$'\n'"${body#*$'\n'}"
}

zline_hook add post_render prompt_tide_divider
zline init

prompt_tide_mode_redraw() {
  local mode="${ZHM_MODE:-${KEYMAP:-${_zline_vi_mode:-main}}}"
  [[ "$mode" == "${_tide_last_mode-}" ]] && return 0
  typeset -g _tide_last_mode="$mode"
  zline_render
  zle reset-prompt
}

autoload -Uz add-zle-hook-widget
add-zle-hook-widget line-pre-redraw prompt_tide_mode_redraw
