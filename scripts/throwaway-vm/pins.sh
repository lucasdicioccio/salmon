# What an image of the throwaway machines is made from. Read by scripts/remote-build.sh and, in
# the guest, by provision.sh. After a change here: scripts/remote-build.sh vm-image
# shellcheck shell=bash disable=SC2034
BASE_URL=https://cloud.debian.org/images/cloud/trixie/20261217-2695/debian-13-generic-amd64-20261217-2695.qcow2
BASE_SHA512=9f1a8c1fbca490070086a4c815400a9e6da6815aabe14cc855f295177feb51b4d24eb88beeafcd8979231f7b0571b03cea264aa4a1c4eb8e18fcbcf8fb953c96
# Debian's packages as they were at this moment
DEBIAN_SNAPSHOT=20261227T143254Z
GHC_URL=https://downloads.haskell.org/~ghc/9.10.3/ghc-9.10.3-x86_64-deb12-linux.tar.xz
GHC_SHA256=1ac63f04eac0ad551d45cbde38f27e0e3f43ceefd98833fae1fa3f2dbd042367
CABAL_URL=https://downloads.haskell.org/~cabal/cabal-install-3.16.1.0/cabal-install-3.16.1.0-x86_64-linux-deb12.tar.xz
CABAL_SHA256=209987f6abdd1119f6b2674a0d1012857a783464774708cb4f3fd9e156ea7bea
