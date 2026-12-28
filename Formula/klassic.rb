# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.14.0"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.14.0/klassic-v0.14.0-aarch64-apple-darwin.tar.gz"
      sha256 "5c9e270a3220ac6f31f14012b0d8a3093b78665796c503d5e8acebec08c4dfd4"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.14.0/klassic-v0.14.0-x86_64-apple-darwin.tar.gz"
      sha256 "cd19a3b1e29b2a64fce051f9b5842b1bfe00a2b5eb2f0f58b0c72be612c26530"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.14.0/klassic-v0.14.0-aarch64-unknown-linux-musl.tar.gz"
      sha256 "a422843c4f522376c8e03f022b81a86a902d38963ccf0518105dfcf3a468117c"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.14.0/klassic-v0.14.0-x86_64-unknown-linux-musl.tar.gz"
      sha256 "ae0f07aa6fd88ce7b82d5661138be846ee0290ec64e14dca9a63515e5fc67254"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
