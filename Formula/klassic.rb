# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.12.0"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.12.0/klassic-v0.12.0-aarch64-apple-darwin.tar.gz"
      sha256 "202f2e4adb1ba3edda74e5ff703efb2838c6de17a38d96f8e389d80b56463110"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.12.0/klassic-v0.12.0-x86_64-apple-darwin.tar.gz"
      sha256 "96c6eea925cf5159140fb13380b1a2129201d5e613f9c171db4d2ec07e99a339"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.12.0/klassic-v0.12.0-aarch64-unknown-linux-musl.tar.gz"
      sha256 "b901a169240e05d0fb0e7405bef7255dc7f5bbc43821589d919f36a113a92703"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.12.0/klassic-v0.12.0-x86_64-unknown-linux-musl.tar.gz"
      sha256 "8a8b489fea2ff8fb9f71187e4606a4499c1ba9971665aa6687c67ab288e4178f"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
