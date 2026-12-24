# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.11.0"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.11.0/klassic-v0.11.0-aarch64-apple-darwin.tar.gz"
      sha256 "7e8d73c55d9c35d34769ca2729d8ed5c70574f8dcbd9b59f7e56b647d32f79db"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.11.0/klassic-v0.11.0-x86_64-apple-darwin.tar.gz"
      sha256 "69b83b849d1b3acf15e73045cca170623f5f8edb94089467c592d514cd187728"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.11.0/klassic-v0.11.0-aarch64-unknown-linux-musl.tar.gz"
      sha256 "b07e619d417ce653bd6d329639aabdc1f0f0e3d5842e0b614e6d682ebfc56236"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.11.0/klassic-v0.11.0-x86_64-unknown-linux-musl.tar.gz"
      sha256 "ea887858b1abc22cfb22d0d38f2fc0b07d47c61f272293968c5ffdbf4cf092af"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
