# Written by tools/package_managers.py.
class Klassic < Formula
  desc "Statically typed language that writes native executables itself"
  homepage "https://klassic.github.io/klassic/"
  version "0.17.0"
  license "MIT"

  on_macos do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.17.0/klassic-v0.17.0-aarch64-apple-darwin.tar.gz"
      sha256 "b622f8d230a052c2b6d92e59e1a1c1f894aad8b1552d581ad2212605da29a092"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.17.0/klassic-v0.17.0-x86_64-apple-darwin.tar.gz"
      sha256 "31fb00b2643797f2952da8b41dacae3936905b4bd52291feb46cb537875e4cc3"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/klassic/klassic/releases/download/v0.17.0/klassic-v0.17.0-aarch64-unknown-linux-musl.tar.gz"
      sha256 "cd1b3a98581ae4c1b73a501ddd33e74eb380954edbe3087a77a3dac604ee4405"
    end
    on_intel do
      url "https://github.com/klassic/klassic/releases/download/v0.17.0/klassic-v0.17.0-x86_64-unknown-linux-musl.tar.gz"
      sha256 "b20ded812af86bef9d37a3ccdac8b815245953b26714338c593aaade76737913"
    end
  end

  def install
    bin.install "klassic"
  end

  test do
    assert_match version.to_s, shell_output("#{bin}/klassic --version")
  end
end
