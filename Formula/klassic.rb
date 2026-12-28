# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.13.0"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.13.0/klassic-v0.13.0-aarch64-apple-darwin.tar.gz"
      sha256 "cefeeee9e4b5f429347cfdda7605f7303aeddb1d00e793a31cd0bae3bb8b76e7"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.13.0/klassic-v0.13.0-x86_64-apple-darwin.tar.gz"
      sha256 "27e168eef7c48c20728ff54613f1ed19c69205495c9bf42c98a7fd7725495bd8"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.13.0/klassic-v0.13.0-aarch64-unknown-linux-musl.tar.gz"
      sha256 "58ca1c3dcab5332364c61a60360495d10a988874ca713118bf1e6ad96d6d3315"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.13.0/klassic-v0.13.0-x86_64-unknown-linux-musl.tar.gz"
      sha256 "a521060cd9367b76d1830ec0c8a2ebedd621a853fc6ea5232ed3c7f213b03039"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
