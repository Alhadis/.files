#!/bin/sh

#
# update-lists.sh: Regenerate lists of installed packages and software,
# Output is written to a detached branch of this repository, and updated
# annually on New Year's Eve.
#
set -e

# Special mode used to remind me to turn my other laptop on (because I WILL forget)
case $1 in --preflight)
	# If we're unable to connect to OpenBSD via SSH, assume the laptop's turned off
	if ! ssh aztec.ziggurat 'id -un' 2>/dev/null | grep -qxF "$USER"; then
		osascript <<-'APPLESCRIPT'
			set noticeBody to "Make sure laptop has booted up before `update-lists.sh` runs at 11:45 PM."
			set noticeTitle to "OpenBSD laptop isn’t running for EOY list-updates"
			display notification noticeBody with title noticeTitle sound name "Glass"
			display alert noticeTitle message noticeBody as warning
			return
		APPLESCRIPT
		exit 2
	fi; exit
;; esac

# Verify that each of the specified commands are available
have(){
	while [ $# -gt 1 ]; do
		command >/dev/null 2>&1 -v "$1" || return 1
		shift
	done
}

# Delete an existing record file or directory of records
nuke(){
	[ -e "$1" ] || return
	echo >&2 "Deleting: $1"
	if [ -d "$1" ]
	 	then rm -rfv "$1"
		else rm -vf  "$1"
	fi
}

# Checkout a copy of the detached branch used for storing yearly install reports
checkout='/tmp/EOY-Lists/'
rm -rf "$checkout"
git clone --branch=lists 'git@github.com:Alhadis/.files.git' "$checkout"
cd "$checkout"

# List packages installed using OpenBSD's built-in package manager
pkgs=`ssh aztec.ziggurat 'pkg_info -mz'`
if [ -n "$pkgs" ]; then
	printf %s "$pkgs" > openbsd-pkgs.txt
else
	echo >&2 "Failed to list installed OpenBSD packages"
	exit 1
fi


# List globally-installed NPM packages
if have npm
	then npm list --global --json | tabfix > npm.json
	else nuke npm.json
fi

# List Python packages
if have python; then
	mkdir -p Python
	cd Python
	python --version > VERSION
	
	if have pipx; then
		pipx list --include-injected --json | tabfix > pipx.json
		printf >> VERSION 'pipx: %s\n' "`pipx --version`"
	else
		nuke pipx.json
		printf >> VERSION 'pipx: not found\n'
	fi
	
	if have pip; then
		printf >> VERSION "pip: %s\n" "`pip --version`"
		pip list --user --not-required --format=json | sed '
			s/^\[/&\n	/; s/}\]$/}\n]/
			:a
			/}, {/ {
				s//},\n	{/
				ta
			}' \
		> pip.json
	else
		printf >> VERSION 'pip: not found\n'
		nuke pip.json
	fi
	cd - >/dev/null && rmdir Python 2>/dev/null || :
fi

# List Ruby gems
if have gem
	then gem list --local --details | grep -vF '*** LOCAL GEMS ***' > rubygems.txt
	else nuke rubygems.txt
fi

# List non-core Perl modules installed from CPAN
if have perl cpan; then
	core=`perl -MModule::CoreList -E '
		my $version = version->new($^V)->numify;
		my %modules = %{Module::CoreList->find_version($version)};
		while((my ($key, $value)) = each %modules){
			$value = "" unless defined $value;
			say "$key\t$value";
		}
	' | sort -h`
	cat > cpan.tsv <<-END
		# To install: \`cut -f1 cpan.tsv | xargs cpan -Ti\`
		# Generated on: `date -R`
		`cpan -l 2>/dev/null | sort -h | grep -vxF "$core" | grep -v '^Loading internal logger' | uniq`
	END
else nuke cpan.tsv
fi

# List information on Homebrew-installed software and tapped repositories
if have brew git jq xargs; then
	mkdir -p Homebrew && cd Homebrew
	dir=`pwd`
	brew bundle dump
	brew --version > VERSION
	sed -i~ '/^vscode /d' Brewfile && rm -f ./*~
	brew tap | xargs brew tap-info --json | jq -r '.[] | [.user, .remote, .path] | @tsv' \
	| while IFS=`printf '\t'` read -r user remote path; do
		cd "$path"
		if git status --porcelain=1 -u | grep -q .; then
			case $user in "$remote");; *)
				# Case mismatch between tap's owner and username reported by Homebrew
				cased=`printf '%s\n' "$remote" | sed -E 's/^.*('"$user"')\/.*/\1/I'`
				if [ "`printf '%s\n' "$user" "$cased" | tr '[A-Z]' '[a-z]' | uniq | wc -l`" -eq 1 ]
				then user="$cased"
				fi
			;; esac
			
			url="$remote"
			branch=`git branch --show-current`
			remote=`git config get "branch.$branch.remote"`
			origin=`git config get "branch.$branch.merge"`
			origin="${origin#refs/heads/}"
			case $branch in "$origin");; *)
				branch="$branch (remote: $remote/$origin)"
			;; esac
			
			output="$dir/${path##*/}.patch"
			cat > "$output" <<-EOF
				Date: `date -R`
				Owner: $user
				Remote: ${url:-NONE}
				Commit: `git show --no-patch --format=%H`
				Branch: $branch
				
				-- >8 --
			EOF
			git add -N .
			git diff --patch --diff-algorithm=patience >> "$output"
		fi
	done
	cd "$dir/.."
else nuke Homebrew
fi

msg="Save install lists for `date +%Y`"
oid=`git log --grep="$msg" --format='format:%H'`
if [ -n "$oid" ]; then
	echo >&2 "Error: A commit with the following subject-line already exists!"
	echo >&2 "       \"$msg\""
	echo >&2 "       This shouldn't happen. Aborting script."
fi
git add --all .
git commit -m "$msg"
