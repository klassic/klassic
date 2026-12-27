# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.12.1"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.12.1/klassic-v0.12.1-aarch64-apple-darwin.tar.gz"
      sha256 "4e338b046bc5f43b4169761716309cdaaca9d558b1802f8134f79135893eca11"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.12.1/klassic-v0.12.1-x86_64-apple-darwin.tar.gz"
      sha256 "f21625785f4f2e5e90bf0577a3a6d88d1e570059e95343ba629cb8e970498740"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.12.1/klassic-v0.12.1-aarch64-unknown-linux-musl.tar.gz"
      sha256 "55e675240027d7a83d3723f087a41d58e68fced0ddd04ab819caf992bf0486fd"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.12.1/klassic-v0.12.1-x86_64-unknown-linux-musl.tar.gz"
      sha256 "022c7f984caf8ade649d293d2b40b6ae4df941f1459c756603ffa9138778f999"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
