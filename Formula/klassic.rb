# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.10.0"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.10.0/klassic-v0.10.0-aarch64-apple-darwin.tar.gz"
      sha256 "3990f52a4678892e6cf033d1aa3fd951262cbc1dec2b26e9105d265d3592f712"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.10.0/klassic-v0.10.0-x86_64-apple-darwin.tar.gz"
      sha256 "0d0448789150433f8444e01f6e253b9da2d3b9e775551462ed35acad2a03a4ff"
    end
  end

  on_linux do
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.10.0/klassic-v0.10.0-x86_64-unknown-linux-musl.tar.gz"
      sha256 "fadad6a7f129420d9ab260e0ec4f5f3ad23b8992fd2c03d6862ee6ed9cd896c3"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
