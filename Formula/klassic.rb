# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.16.0"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.16.0/klassic-v0.16.0-aarch64-apple-darwin.tar.gz"
      sha256 "65cec06d85086057df507c147432eacc2b84c7a078fde35434c3fac21280d851"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.16.0/klassic-v0.16.0-x86_64-apple-darwin.tar.gz"
      sha256 "3e5df4b201ba1cc3629dc0079aa30f1597e245238a7aa38ae5d94f76bb770b36"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.16.0/klassic-v0.16.0-aarch64-unknown-linux-musl.tar.gz"
      sha256 "840d128dc228b03370c6800c0963ed074fc99cc63ef6c5f1673e13b13bdb5071"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.16.0/klassic-v0.16.0-x86_64-unknown-linux-musl.tar.gz"
      sha256 "ca439f4d747136063189c3f38c594402df7537ebd9752b04216f73e48702d843"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
