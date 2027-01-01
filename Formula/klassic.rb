# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.18.0"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.18.0/klassic-v0.18.0-aarch64-apple-darwin.tar.gz"
      sha256 "79a198ad59efb89d31962fa1e7b5b84f087c382283cc5a1d759e1786626deacb"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.18.0/klassic-v0.18.0-x86_64-apple-darwin.tar.gz"
      sha256 "81b8fedb93f000c81ad71fe2c901101676ad75406fafab7e44e2d1aa8f770761"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.18.0/klassic-v0.18.0-aarch64-unknown-linux-musl.tar.gz"
      sha256 "81b7a69d56e9a86debd78793dea12e6745c5db00611ff572dee4eacdf5c89ffd"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.18.0/klassic-v0.18.0-x86_64-unknown-linux-musl.tar.gz"
      sha256 "a6c46c561fa9dd18b2c88ee9c5995704bad0922f322a3aa1e6484158e84c1e13"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
