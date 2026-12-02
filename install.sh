#!/bin/sh

#
# install.sh: Quickly setup a new workstation
# shellcheck disable=SC2317
#
cd ~ || exit

# Assume that systems without doas(1) have sudo(1) installed by default
command -v doas >/dev/null 2>&1 || doas()(sudo "$@")

# Silence is golden
[ -e .hushlogin ] || touch .hushlogin

# Create symlinks in $HOME
dotfiles='
	.alacritty.yml
	.bash_logout
	.bash_profile
	.curlrc
	.exrc
	.gitconfig
	.inputrc
	.irbrc
	.manpath
	.npmrc
	.profile
	.vimrc
	.wgetrc
	.Xdefaults
	.xinitrc
	.zshenv
	.zshrc
'
# Link `$HOME/$file` to `$HOME/.files/$file` unless it's already symlinked
# shellcheck disable=SC2086
for file in $dotfiles; do [ -h $file ] || {
	ln -sf .files/$file
	printf 'Symlinked: %s -> %s\n' $file .files/$file;
}
done; unset file


# Link SSH config
[ ! -s .ssh/config ] && {
	ln -f .files/etc/ssh-config .ssh/config
	printf 'Linked: %s -> %s\n' .files/etc/ssh-config .ssh/config
}

# Tighten permissions on `~/.ssh' directory
chmod go-rwx .ssh/*

# Create symlinks for utime(1)
dir=~/.files/var/bin
[ -d "$dir" ]       || mkdir -p "$dir"
[ -h "$dir/mtime" ] || ln -sf ../../bin/utime "$dir/mtime"
[ -h "$dir/atime" ] || ln -sf ../../bin/utime "$dir/atime"


# Link Konsole profile
command -v konsole >/dev/null 2>&1 && [ ! -h .local/share/konsole ] && {
	[ -d .local/share ] || mkdir -p .local/share
	rm -rf .local/share/konsole
	ln -sf ~/.files/etc/konsole .local/share/konsole
}

# Install editor and console fonts
set -- \
	.files/share/desktop/Menlig.otf \
	.files/share/desktop/gallant12x22.ttf;
if [ "`uname -s`" = Darwin ]; then
	mkdir -p ~/Library/Fonts
	while [ "$1" ]; do
		# shellcheck disable=SC3013
		[ "$1" -ef ~/Library/Fonts/"${1##*/}" ] ||
		ln -f "$1" ~/Library/Fonts
		shift
	done
else
	fonts=/usr/local/share/fonts
	while [ "$1" ]; do
		[ -e "$fonts/${1##*/}" ] ||
		doas cp "$1" "$fonts"
		shift
	done
	unset fonts
fi


# Install event reminders
command -v calendar >/dev/null 2>&1 && [ ! -d ~/.calendar ] && {
	set -- .files/share/calendar .calendar
	ln -sf "$@" && printf 'Symlinked: %s -> %s\n' "$@"
}

# Link Inkscape preferences
[ -d .config/inkscape ] && {
	ln -sf ~/.files/etc/inkscape/preferences.xml .config/inkscape/
}

# Link yt-dlp(1) configuration
command -v yt-dlp >/dev/null 2>&1 && {
	[ -d .config/yt-dlp ] || mkdir -p .config/yt-dlp
	ln -sf ~/.files/etc/yt-dlp.conf .config/yt-dlp/config
}

# Link paper-size definitions
[ -h .config/paperspecs ] || {
	[ -d .config ] || mkdir -p .config
	ln -sf ~/.files/etc/paperspecs .config/
}

# Link Troff macros
# shellcheck disable=SC2167,SC2165
for tmac in /usr/local /usr; do
	cd >/dev/null 2>&1 "$tmac/share/groff/site-tmac" || \
	cd >/dev/null 2>&1 "$tmac/etc/groff/site-tmac"   || \
	continue
	for tmac in ~/.files/share/tmac/*; do
		[ ! -h "./${tmac##*/}" ] || continue
		[ -w "$PWD" ] && unset doas || doas='doas'
		printf 'Linked: %s -> %s\n' "$tmac" "$PWD"
		$doas ln -sf "$tmac" .
	done
	cd - >/dev/null 2>&1 && break
done; unset tmac

# Link Contour configuration
command -v contour >/dev/null 2>&1 && {
	[ -d .config/contour ] || mkdir -p .config/contour
	ln -sf ~/.files/etc/contour.yml .config/contour/
}

# Configure GNOME
command -v gsettings >/dev/null 2>&1 && [ "$DISPLAY" ] && {
	gsettings set org.gnome.desktop.interface cursor-blink false
	gsettings set org.gnome.desktop.interface monospace-font-name "Menlig 13"
	gsettings set org.gnome.desktop.interface show-battery-percentage true
	gsettings set org.gnome.desktop.peripherals.keyboard delay 200
	gsettings set org.gnome.desktop.peripherals.keyboard repeat-interval 60
	gsettings set org.gnome.desktop.wm.preferences audible-bell false
	
	# Desktop wallpaper
	uri="file://$HOME/.files/share/desktop/wallpaper.jpg"
	gsettings set org.gnome.desktop.background picture-uri "$uri"
	gsettings set org.gnome.desktop.background picture-uri-dark "$uri"
	
	# Configure terminal profile
	key='org.gnome.Terminal.Legacy.Profile:/org/gnome/terminal/legacy/profiles:'
	key="$key/:`gsettings get org.gnome.Terminal.ProfilesList default | tr -d \'\\\"`/"
	gsettings set "$key" audible-bell false
	gsettings set "$key" cursor-shape ibeam
	gsettings set "$key" login-shell true
	gsettings set "$key" scrollback-unlimited true
	gsettings set "$key" text-blink-mode 'never'
	gsettings set "$key" visible-name 'Default'
	gsettings set "$key" use-theme-colors false
	gsettings set "$key" foreground-color '#ffffff'
	gsettings set "$key" background-color '#000000'
	gsettings set "$key" background-transparency-percent 15
	gsettings set "$key" default-size-columns 110
	gsettings set "$key" default-size-rows 30
	
	# Default text-editor
	gsettings set org.gnome.TextEditor highlight-current-line true
	gsettings set org.gnome.TextEditor highlight-matching-brackets true
	gsettings set org.gnome.TextEditor indent-style 'tab'
	gsettings set org.gnome.TextEditor indent-width -1
	gsettings set org.gnome.TextEditor show-line-numbers true
	gsettings set org.gnome.TextEditor spellcheck false
	gsettings set org.gnome.TextEditor tab-width 4
}

# Configure GNU Nano
command -v nano >/dev/null 2>&1 && make -C ~/.files/share/nano

# Configure Xfce4
command -v startxfce4 >/dev/null 2>&1 && [ "$DISPLAY" ] && {
	xfconf-query -nt int -c keyboards -p /Default/KeyRepeat/Delay -s 200
	xfconf-query -nt int -c keyboards -p /Default/KeyRepeat/Rate  -s 60
	xfconf-query -nt int -c xfwm4     -p /general/workspace_count -s 1
	xfconf-query -nt string -c xfce4-desktop \
		-p /backdrop/screen0/monitorLVDS-1/workspace0/last-image \
		-s ~/.files/share/desktop/wallpaper.jpg
	xfconf-query -nt int  -c xfce4-screensaver -p /lock/saver-activation/delay -s 5
	xfconf-query -nt int  -c xfce4-screensaver -p /saver/idle-activation/delay -s 10
	xfconf-query -nt bool -c xfce4-screensaver -p /saver/fullscreen-inhibit    -s true
	xfconf-query -nt string -c xfce4-keyboard-shortcuts \
		-p /commands/custom/Super_L \
		-s xfce4-popup-applicationsmenu

	# Symlink xfce4-terminal(1) configuration
	[ -h .config/xfce4/terminal ] || {
		rm -rf .config/xfce4/terminal
		ln -sf ~/.files/etc/xfce4/terminal .config/xfce4/terminal
		chmod -w .config/xfce4/terminal/accels.scm
	}
}

# Link Audacity preferences
# shellcheck disable=SC2165,SC2167,SC3009
for dir in ~/Library/Application\ Support/audacity ~/.audacity-data; do
	[ -d "$dir" ] || continue
	link=~/.files/etc/audacity/config
	[ -h "$link" ] || ln -sfh "$dir" "$link"
	for dir in "${link%/*}"/{Macros,Plug-Ins}; do
		set -- "${link%/*}/${dir##*/}" "$link/${dir##*/}"
		[ -h "$2" ] || rm -rf "$2" && ln -sfh "$@"
	done
	break
done


# Perform platform-specific install stuff
case `uname -s` in
	OpenBSD)
		doas ln -sf ~/.files/etc/hosts          /etc
		doas ln -sf ~/.files/etc/sysctl.conf    /etc
		doas ln -sf ~/.files/etc/wsconsctl.conf /etc
	;;
	[Dd]arwin)
		cd ~/.files/etc/darwin && make
	;;
esac


# Install Python packages
have pipx && {
	pipx install maigret pyglossary pygments id2xml yt-dlp
	pipx inject yt-dlp \
		brotli \
		certifi \
		curl_cffi \
		mutagen \
		pycryptodomex \
		requests \
		secretstorage \
		websockets \
		xattr \
		yt-dlp-ejs
	pipx upgrade-all --include-injected
	"`pipx environment -V PIPX_BIN_DIR`/yt-dlp" -U
}


# Install CPAN modules used by userland Perl programs
have cpan && cpan \
	Archive::Extract \
	Data::Plist \
	File::Which \
	IPC::Run \
	Mac::Alias::Parse \
	Mac::Finder::DSStore \
	Mac::AppleSingleDouble \
	Regexp::Grammars

# Symlink CPAN module(s) being developed locally
dir="${PERL5LIB%%:*}"
if [ -d "$dir" ] && [ ! -d "$dir/Data/Dumper" ]; then
	mkdir -p "$dir/Data"
	[ -d ~/Labs/Data-Dumper-PP/.git ] || (cd ~/Labs && gh Data-Dumper-PP)
	ln -sf ~/Labs/Data-Dumper-PP/Data/Dumper "$dir/Data/Dumper"
fi; unset dir


exit
# XXX: Leave NPM package installation alone for now, it slows everything else
# down (such as when running `install.sh` to repair missing/deleted symlinks).

# Install Node programs
command -v npm >/dev/null 2>&1 && {
	npm=`npm --global root`
	install=
	modules='
		acorn
		babel-eslint
		c8
		chai
		clean-css-cli
		coffeelint
		cson
		electron
		eslint
		guess-sig
		hint
		jsdoc
		karma
		karma-coverage
		karma-chrome-launcher
		karma-firefox-launcher
		karma-mocha-reporter
		karma-mocha
		mocha
		mocha-when
		nyc
		ppjson
		prettier
		rollup
		semver
		terser
		tslint
		ts-node
		typedoc
		typescript
	'
	case `uname -s` in *BSD)
		modules=`printf %s "$modules" | grep -v electron` ;;
	esac
	for module in $modules; do
		[ -d "$npm/$module" ] || install="$install $module";
	done
	# shellcheck disable=SC2086
	[ "$install" ] && npm --global install $install
	unset install module
}
