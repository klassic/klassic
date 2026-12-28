# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.15.0"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.15.0/klassic-v0.15.0-aarch64-apple-darwin.tar.gz"
      sha256 "8ff77c903af0a91b57fb71695ac4e8808864e08749476054cd67ffdafc48d28e"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.15.0/klassic-v0.15.0-x86_64-apple-darwin.tar.gz"
      sha256 "137632002ced7bb1a8f05df7108463924b47bb7f059b2ddcf2c843ba6cc888b4"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.15.0/klassic-v0.15.0-aarch64-unknown-linux-musl.tar.gz"
      sha256 "fae65cb6befd2abdf15481d5f351d57efcdf374aa66ea886471844861ef2de41"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.15.0/klassic-v0.15.0-x86_64-unknown-linux-musl.tar.gz"
      sha256 "8980206a430cf9d1c621989dc370010dde23c3341695aaa55494cb18bd450724"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
