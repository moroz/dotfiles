#!/usr/bin/env -S bash -eu

mkdir -p $HOME/.config/{fontconfig,rofi,powershell}

[[ -e $HOME/.config/nvim ]] || ln -s $HOME/.dotfiles/nvim $HOME/.config/nvim
[[ -e $HOME/.config/nvim-minimal ]] || ln -s $HOME/.dotfiles/nvim-minimal $HOME/.config/nvim-minimal
[[ -e $HOME/.config/helix ]] || ln -s $HOME/.dotfiles/helix $HOME/.config/helix

[[ -L $HOME/.tmux.conf ]] || ln -s $HOME/.dotfiles/.tmux.conf $HOME/.tmux.conf
[[ -L $HOME/.prettierrc.json ]] || ln -s $HOME/.dotfiles/.prettierrc.json $HOME/.prettierrc.json
[[ -L $HOME/.eslintrc.js ]] || ln -s $HOME/.dotfiles/.eslintrc.js $HOME/.eslintrc.js
[[ -L $HOME/.spacemacs ]] || ln -s $HOME/.dotfiles/.spacemacs $HOME/.spacemacs
[[ -L $HOME/.psqlrc ]] || ln -s $HOME/.dotfiles/.psqlrc $HOME/.psqlrc
[[ -L $HOME/.gitignore ]] || ln -s $HOME/.dotfiles/.gitignore $HOME/.gitignore
[[ -L $HOME/.config/fontconfig/fonts.conf ]] || ln -s $HOME/.dotfiles/fonts.conf $HOME/.config/fontconfig/fonts.conf
[[ -L $HOME/.config/i3 ]] || ln -s $HOME/.dotfiles/i3 $HOME/.config/i3
[[ -L $HOME/.Xresources ]] || ln -s $HOME/.dotfiles/.Xresources $HOME/.Xresources
[[ -L $HOME/.config/rofi/config.rasi ]] || ln -s $HOME/.dotfiles/config.rasi $HOME/.config/rofi/config.rasi
[[ -L $HOME/.doom.d ]] || ln -s $HOME/.dotfiles/.doom.d $HOME/.doom.d
[[ -L $HOME/.ideavimrc ]] || ln -s $HOME/.dotfiles/.ideavimrc $HOME/.ideavimrc
git config --global core.excludesfile ~/.gitignore

mkdir -p ~/.claude ~/.claude/skills
[[ -L $HOME/.claude/CLAUDE.md ]] || ln -s $HOME/.dotfiles/CLAUDE.md $HOME/.claude/CLAUDE.md
[[ -L $HOME/.claude/settings.json ]] || ln -s $HOME/.dotfiles/claude/settings.json $HOME/.claude/settings.json

# Codex and agy (Antigravity CLI) read the same global instructions as Claude.
# An existing AGENTS.md is left alone.
mkdir -p ~/.codex ~/.codex/skills ~/.gemini ~/.gemini/config/skills
for dir in .codex .gemini; do
  [[ -e $HOME/$dir/AGENTS.md || -L $HOME/$dir/AGENTS.md ]] || ln -s $HOME/.dotfiles/CLAUDE.md $HOME/$dir/AGENTS.md
done

# Link shared skills across Claude Code, Codex, and Antigravity CLI.
for skill_dir in "$HOME/.dotfiles/claude/skills"/*/; do
  [[ -d "$skill_dir" ]] || continue
  skill_name=$(basename "$skill_dir")
  for target_dir in "$HOME/.claude/skills" "$HOME/.codex/skills" "$HOME/.gemini/config/skills"; do
    [[ -e "$target_dir/$skill_name" || -L "$target_dir/$skill_name" ]] || ln -s "${skill_dir%/}" "$target_dir/$skill_name"
  done
done

mkdir -p ~/.config/mise
[[ -L $HOME/.config/mise/config.toml ]] || ln -s $HOME/.dotfiles/mise.config.toml $HOME/.config/mise/config.toml

mkdir -p ~/.local/bin
[[ -L $HOME/.local/bin/launch_terminal.sh ]] || ln -sf $(realpath ~/.dotfiles/launch_terminal.sh) ~/.local/bin/

[[ -f $HOME/.zshrc ]] || echo ". ~/.dotfiles/.zshrc" > ~/.zshrc

# zoxide, with cd aliased to z. Interactive shells only, and not in Claude
# Code: its shell snapshot would carry the alias into the commands it runs.
# Added even when zoxide is missing; the shell warns until it is installed.
grep -q 'zoxide init' ~/.zshrc || cat >> ~/.zshrc <<'EOF'

if [[ -o interactive && -z $CLAUDECODE ]]; then
  if command -v zoxide >/dev/null; then
    eval "$(zoxide init zsh)"
    alias cd=z
  else
    echo "warning: zoxide is not installed, cd is not aliased to z" >&2
  fi
fi
EOF

[[ -f $HOME/.config/powershell/Microsoft.PowerShell_profile.ps1 ]] || ln -s $HOME/.dotfiles/Microsoft.PowerShell_profile.ps1 $HOME/.config/powershell/Microsoft.PowerShell_profile.ps1

if [[ ! -L ~/.config/jj/config.toml ]]; then
  rm -f ~/.config/jj/config.toml
  mkdir -p ~/.config/jj
  ln -s $HOME/.dotfiles/jj/config.toml ~/.config/jj/config.toml
fi

mkdir -p ~/.ctags.d
[[ -f $HOME/.ctags.d/default.ctags ]] || ln -s $HOME/.dotfiles/.ctags $HOME/.ctags.d/default.ctags

mkdir -p ~/.config/zed
for file in settings.json keymap.json; do
  [[ -L $HOME/.config/zed/$file ]] || ln -sf "$HOME/.dotfiles/zed/$file" "$HOME/.config/zed/$file"
done

if [[ "$(uname)" == 'Darwin' ]]; then
  [[ -f "/Library/Keyboard Layouts/Custom Dvorak.keylayout" ]] || sudo cp "$HOME/.dotfiles/Custom Dvorak.keylayout" /Library/Keyboard\ Layouts
  [[ -f "/Library/Keyboard Layouts/Dvorak Esperanto.keylayout" ]] || sudo cp "$HOME/.dotfiles/Dvorak Esperanto.keylayout" /Library/Keyboard\ Layouts
  defaults write -g ApplePressAndHoldEnabled -bool false
  mkdir -p $HOME/Pictures/screenshots
  defaults write com.apple.screencapture location $HOME/Pictures/screenshots

  # SSH agent for FIDO keys, with touch notifications (installs oshirase).
  $HOME/.dotfiles/ssh/install-macos.sh
elif [[ "$(uname)" == 'Linux' ]] && systemctl --user show-environment >/dev/null 2>&1; then
  # The same on a Linux desktop; skipped without a systemd user session.
  $HOME/.dotfiles/ssh/install-linux.sh
fi

mkdir -p ~/.config/zed
for file in keymap.json settings.json; do
    [[ -L $HOME/.config/zed/$file ]] || ln -sf $HOME/.dotfiles/zed/$file $HOME/.config/zed/$file
done
