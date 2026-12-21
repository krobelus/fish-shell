#!/bin/sh

set -eu

command -v dh
command -v dh_autoreconf
command -v dput
command -v dpkg-buildpackage
command -v osc

version=$1
mkdir /tmp/gpg
echo "$SIGNING_GPG_KEY" > /tmp/gpg/signing-gpg-key
artefact_path=/tmp/fish-built
if ! [ -e "$artefact_path/fish-$version.tar.xz" ]; then
    mkdir "$artefact_path"
    FISH_ARTEFACT_PATH=$artefact_path ./build_tools/make_tarball.sh
fi
FISH_ARTEFACT_PATH=$artefact_path \
    DEB_SIGN_KEYFILE=/tmp/gpg/signing-gpg-key \
    ./build_tools/make_linux_packages.sh $version

major_version=4

# Check if osc has write access to OBS.
obs_projects="shells:fish shells:fish:release:$major_version"
meta=$(mktemp)
for obs_project in $obs_projects
do
    osc api /source/"$obs_project"/_meta >"$meta"
    osc api -X PUT -T "$meta" /source/"$obs_project"/_meta
done
rm "$meta"

(
    # Upload Ubuntu packages.
    cd "$artefact_path"
    cat >/tmp/dput.cf <<EOF
[fish-release-$major_version]
fqdn = ppa.launchpad.net
method = ftp
login = anonymous
incoming = ~fish-shell/release/ubuntu/$major_version
allow_unsigned_uploads = 0
EOF
    for i in "fish_$version-1~"*.changes
    do
        dput -c /tmp/dput.cf "fish-release-$major_version" "$i"
    done
)

(
    mkdir "$artefact_path/obs"
    cd "$artefact_path/obs"
    rpmversion=$(echo "$version" | sed -e 's/-/+/' -e 's/-/./g')
    for obs_project in $obs_projects
    do {
        osc checkout "$obs_project/fish"
        (
            cd "$obs_project/fish"
            rm ./*.tar.* ./*.dsc
            ln -s "$artefact_path/fish_$version.orig.tar.xz" .
            ln -s "$artefact_path/fish_$version.orig-cargo-vendor.tar.xz" .
            ln -s "$artefact_path/fish_$version-1.debian.tar.xz" .
            ln -s "$artefact_path/fish_$version-1.dsc" .
            sed -e "s/@version@/$version/g" \
                -e "s/@RPMVERSION@/$rpmversion/g" \
                <"$artefact_path/fish-$version/fish.spec.in" >fish.spec
            osc addremove
            osc commit -m "New release: $version"
        )
    } done
)
