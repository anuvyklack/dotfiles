#!/usr/bin/env zsh
#  ██               ███  ██                                          ██
# ░██              ░░██ ░░                                          ░██
# ░██████    █████  ░██  ██  ██   ██      ██████████    █████    ██████   █████
# ░██░░░██  ██░░░██ ░██ ░██ ░░██ ██      ░░██░░██░░██  ██░░░██  ██░░░██  ██░░░██
# ░██  ░██ ░███████ ░██ ░██  ░░███        ░██ ░██ ░██ ░██  ░██ ░██  ░██ ░███████
# ░██  ░██ ░██░░░░  ░██ ░██   ██░██       ░██ ░██ ░██ ░██  ░██ ░██  ░██ ░██░░░░
# ░██  ░██ ░░█████  ░██ ░██  ██ ░░██      ███ ░██ ░██ ░░█████  ░░██████ ░░█████
# ░░   ░░   ░░░░░   ░░  ░░  ░░   ░░      ░░░  ░░  ░░   ░░░░░    ░░░░░░   ░░░░░
#
# This file is loaded from `.zshrc` and configures `anuvyklack/zsh-helix-mode`.
#
# * Config

# ESC (^[) switches to normal mode, but it is also the prefix of escape
# sequences (arrow keys, etc.), so after ESC the line editor waits $KEYTIMEOUT
# (in hundredths of a second) for more bytes before acting. The zsh default is
# 40 (400ms); 10 (100ms) feels near-instant while leaving enough delay for
# multi-byte sequences.
KEYTIMEOUT=10

# ZHM_STYLE_SELECTION sets Onelight's selection background.
ZHM_STYLE_SELECTION='bg=#d6e4fa'

# Integration with `zsh-syntax-highlighting`.
zhm-add-update-region-highlight-hook

# Integration with `zsh-autosuggestions`.
ZSH_AUTOSUGGEST_CLEAR_WIDGETS+=(
  zhm_history_prev
  zhm_history_next
  zhm_prompt_accept
  zhm_accept
  zhm_accept_or_insert_newline
)
ZSH_AUTOSUGGEST_ACCEPT_WIDGETS+=(
  zhm_move_right
  zhm_clear_selection_move_right
)
ZSH_AUTOSUGGEST_PARTIAL_ACCEPT_WIDGETS+=(
  zhm_move_next_word_start
  zhm_move_next_word_end
)

# * keys

# C-; — flip selection (native M-;)
bindkey -M hxnor '\e[59;5u' zhm_flip_selections

# * .

# Local Variables:
# eval: (outli-mode 1)
# outline-blank-line: nil
# End:
