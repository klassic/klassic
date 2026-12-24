# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.11.1"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.11.1/klassic-v0.11.1-aarch64-apple-darwin.tar.gz"
      sha256 "52be716c572e27b91631040b4c603e274b4b8cb0fef90ac8339cd1cadf74477a"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.11.1/klassic-v0.11.1-x86_64-apple-darwin.tar.gz"
      sha256 "eb8a940f6fc5ca0926ad6dbf86c1943f302f48c65063ee0c2f614d4371e78c24"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.11.1/klassic-v0.11.1-aarch64-unknown-linux-musl.tar.gz"
      sha256 "19b09ddffbfa08cd5cd4ea043f6cf28d700d7255577785258bbc1ab946a8b9bd"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.11.1/klassic-v0.11.1-x86_64-unknown-linux-musl.tar.gz"
      sha256 "70f54c43e0f6999bd9f67a66afcc296fb2fcf57e7b743bb6a7c839d7edc8b27e"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
