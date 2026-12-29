# Klassic

<img align="right" src="./docs/book/src/images/pico.png" width="128" height="128" alt="Klassic のマスコット、シマエナガの Pico" title="Pico">

<table>
  <tr>
    <td><a href="./README.md">English</a></td>
    <td><strong>日本語</strong></td>
  </tr>
</table>

## スクリプトから、ネイティブなデスクトップアプリへ。ひとつの言語、ひとつのコンパイラで。

**人にも AI エージェントにも、使いやすく。**

Klassic は、Windows、macOS、Linux で動く静的型付きのオブジェクト関数型言語です。
まずは対話環境（REPL）で式を試し、動いたらスクリプトに保存します。
そのコードにウィンドウを付けてビルドすれば、同僚がダブルクリックで開けるアプリになります。

[インストール](#インストール) · [サンプルを試す](#スクリプトで経費を集計する) · [AI アシスタントと連携する](#ai-アシスタントと連携する) · [Klassic の本を読む](https://klassic.github.io/klassic/ja/)

## 怠けたい全てのソフトウェアエンジニアのために

CSV をグラフにしたかっただけなのに、いつの間にかライブラリを選び、手元と CI の微妙な環境の違いを調べ、互換性のあるバージョンの組み合わせを探している。

そんな面倒は、できるだけ言語と標準ツール、標準ライブラリに引き受けさせます。私たちが一度がんばれば、使う人は何度でも怠けられるからです。

- **ネイティブ実行を前提に**
  REPL に入力した式も、スクリプトも、デスクトップアプリも、同じコンパイラがネイティブコードに変換します。
  [高速なビルド](docs/release-notes/v0.15.0.md#faster-builds)で、書いたコードをすぐに試せます。
  世代別 GC はプログラムと並行して動き、停止時間を短く抑える設計です。
- **必要な道具を標準搭載**
  CSV の読み込み、データベースへの問い合わせ、HTTP API の呼び出し、グラフの描画まで、標準ライブラリでできます。
  コードの整形、テスト、性能測定に使うツールと、エディタ用の言語サーバーも付属します。
- **AI と一緒に開発**
  AI エージェントは CLI や内蔵の MCP サーバーを通じて、手元のコンパイラから言語ガイドを取得し、API を検索して、コードの修正案を受け取れます。

[![Windows で動く経費管理アプリ Expenses。経費の合計と費目別のグラフを表示している画面](docs/book/src/media/expenses-windows.webp)](https://klassic.github.io/klassic/ja/#desktop)

経費管理アプリ [Expenses](examples/gui_expenses.kl) は、**ソースファイル 1 つ、外部パッケージはゼロ**。
CSV を開き、表を検索して金額を書き換えると、グラフも更新されます。
[Windows、macOS、Linux での動作を動画で見る](https://klassic.github.io/klassic/ja/#desktop)

## インストール

Linux と macOS ではターミナルで次のコマンドを実行します。

```bash
curl -fsSL https://raw.githubusercontent.com/klassic/klassic/main/install.sh | sh
```

Windows では PowerShell で実行します。

```powershell
irm https://raw.githubusercontent.com/klassic/klassic/main/install.ps1 | iex
```

インストーラーが `PATH` を設定します。[VS Code 拡張機能](https://marketplace.visualstudio.com/items?itemName=klassic.klassic)は `klassic vscode` でインストールできます。コンパイラの更新には `klassic upgrade` を使います。

[リリースページ](https://github.com/klassic/klassic/releases)から実行ファイルをダウンロードするか、`cargo install --git https://github.com/klassic/klassic` でソースからビルドすることもできます。
[Homebrew、Scoop、GitHub Actions でのインストール手順](https://klassic.github.io/klassic/ja/getting-started/install.html)も用意しています。

## スクリプトで経費を集計する

交通費、食費、事務用品費の 3 件を合計してみましょう。次のコードを `expenses.kl` に保存し、`klassic expenses.kl` を実行すると、`Total: 200.0` と表示されます。

```klassic
import std.list

val costs = [("Travel", 120.0), ("Meals", 45.0), ("Office", 35.0)]
val total = costs.map((item) => item._2).sum()
println("Total: #{total}")
```

## ウィンドウに円グラフを描く

合計を求めるコードはそのまま使います。`std.gui` をインポートし、`println` の行を、ウィンドウを開いて見出しと円グラフを表示するコードに置き換えます。これで `expenses.kl` の全体は次のようになります。

```klassic
import std.gui
import std.list

val costs = [("Travel", 120.0), ("Meals", 45.0), ("Office", 35.0)]
val total = costs.map((item) => item._2).sum()

val win = window("Expenses", 480, 360)
heading(win, "Total: #{total}")
pieChart(win, costs).grow()
run()
```

もう一度 `klassic expenses.kl` を実行すると、ウィンドウが開きます。
アプリを配布するときは、配布先に合わせてビルドします。どの開発環境からも、次の 3 つのコマンドを実行できます。

```bash
klassic --target windows-x86_64 build --windowed expenses.kl -o Expenses.exe
klassic --target macos-aarch64 build --windowed expenses.kl -o Expenses
klassic --target linux-x86_64 build expenses.kl -o expenses-linux
```

Klassic は実行ファイルを直接書き出します。C コンパイラ、アセンブラ、外部リンカは不要です。
Linux で GUI アプリを動かすには GTK 3 が必要です。macOS 向けに配布する場合は、[署名と公証の手順](https://klassic.github.io/klassic/ja/native/building.html#programs-with-windows)を参照してください。

| 開発環境 | `klassic build` の出力形式 | クロスコンパイル先 |
| --- | --- | --- |
| Linux x86_64、arm64 | ELF64 | 全ターゲット |
| macOS arm64 | Mach-O | 全ターゲット |
| Windows x86_64 | PE64 | 全ターゲット |

手元のコンパイラが対応するターゲットは `klassic targets` で確認できます。

## AI アシスタントと連携する

**AI に自らを教える言語。** プログラムをコンパイルする `klassic` コマンドで、言語ガイドを読んだり、標準ライブラリの関数の型を調べたり、コードの誤りを確認したりできます。
先ほどのアプリに機能を追加するなら、こんなふうに依頼できます。

> 円グラフの一部をクリックしたら、グラフの下に費目と金額を表示して。
> `std.gui` でグラフのクリックを扱う API を調べて、編集後にファイルをチェックしてね。

AI エージェントは、`klassic mcp` で起動する[内蔵の MCP サーバー](https://klassic.github.io/klassic/ja/getting-started/ai-assistants.html)を利用できます。CLI を直接使う場合は、次のコマンドで調査から修正まで進められます。

```bash
klassic guide                     # 1 ページにまとまった言語ガイドを読む
klassic doc --search "pie chart"  # pieChart とその引数の型を調べる
klassic doc --brief std.gui       # onChartPress の定義を確認する
klassic check --json expenses.kl  # 診断と修正案を JSON で取得する
klassic check --fix expenses.kl   # 修正方法が一意に決まる箇所を直して再検査する
```

[Codex、Claude Code、Antigravity などの接続手順](https://klassic.github.io/klassic/ja/getting-started/ai-assistants.html)を用意しています。
コンパイラを実行できない環境では [llms.txt](https://klassic.github.io/klassic/llms.txt) を参照できます。

## 型推論とパターンマッチ

Klassic は Hindley–Milner 型推論を採用し、`match` がすべてのケースを網羅しているか検査します。
次の `Shape` に新しい図形を追加すると、どの関数に処理を書き足せばよいかをコンパイラが指摘します。

```klassic
enum Shape {
  case Circle(r: Double)
  case Rect(w: Double, h: Double)
}

def describe(s: Shape): String = s match {
  case Circle(r) if r > 100.0 => "a big circle"
  case Circle(r)              => "a circle"
  case Rect(w, h)             => "a #{w}x#{h} box"
}

println(describe(Rect(3.0, 4.0)))   // a 3.0x4.0 box

val ages = %["alice": 30, "bob": 27]
foreach(name in ["alice", "bob"]) {
  println("#{name} is #{ages.getOrElse(name, 0)}")
}
```

[言語ツアー](https://klassic.github.io/klassic/ja/tour/variables.html)では、レコード、型クラス、モジュール、`cleanup` 節、`axiom` と `theorem` を使った証明で何を信頼するかについても解説しています。

## デスクトップアプリのウィジェット

`std.gui` のネイティブウィジェットを組み合わせて、リリースの進捗を確認するダッシュボードを作れます。

```klassic
import std.gui

val win = window("Release", 560)

val numbers = row(win).spacing(12)
val downloads = statistic(card(numbers).padding(16).grow(), "Downloads", "48,250")
setChange(downloads, "+12.4%", "success")
setValues(downloads, [3.0, 4.0, 3.5, 5.0, 6.0, 5.5, 7.0, 8.2])
val done = gauge(card(numbers).padding(16), 60).align("center")

val tasks = table(win, ["Task", "Owner"])
addRow(tasks, ["Write the release notes", "Ada"])
addRow(tasks, ["Translate the new pages", "Grace"])

val line = row(win).spacing(8)
val wish = textField(line).placeholder("A new task").grow()
button(line, "Add", () => { addRow(tasks, [text(wish), "me"]); setText(wish, "") }).primary()

val progress = slider(win, 0, 100, 60, (value) => setValue(done, value))

run()
```

<img src="docs/book/src/media/widgets.webp" width="560" alt="上のコードを Linux で実行した画面。ダウンロード数の推移、進捗ゲージ、タスク一覧、入力欄、追加ボタン、スライダーを表示">

ほかにもグラフ、ツリー、タブ、ダイアログ、キャンバス、予定表、ボードなどが使えます。
[デスクトッププログラム](https://klassic.github.io/klassic/ja/getting-started/desktop-programs.html)と[ウィンドウとウィジェット](https://klassic.github.io/klassic/ja/reference/gui.html)に使い方をまとめています。[`examples/`](examples) の `gui_*.kl` で実際のコードを試せます。

## コマンド一覧

```bash
klassic program.kl                 # 手元の環境向けにビルドして実行
klassic -e '1 + 2'                 # 式をコンパイルして実行し、3 を表示
klassic                            # 型付き REPL を起動。入力ごとにネイティブコードを生成
klassic build program.kl -o out    # 手元の環境向けに実行ファイルを作成
klassic --target windows-x86_64 build program.kl -o out.exe
klassic check src                  # プログラムを実行せずに誤りを検査
klassic check --fix src            # import の不足や名前の綴り間違いを修正
klassic test                       # このディレクトリの @test 関数を実行
klassic fmt src                    # ソースコードを標準の書式に整形
klassic doc -o doc src             # モジュールの説明を Markdown で出力
klassic doc --search "sort by"     # 標準ライブラリを検索
klassic debug program.kl           # gdb または lldb で実行
klassic profile program.kl         # 実行時間とメモリ使用量の内訳を表示
klassic new hello                  # プロジェクトを作成。中で klassic run や klassic build を実行
klassic add tools --git <url>      # Git タグをバージョンとしてパッケージを追加
klassic fetch                      # klassic.toml にあるパッケージを取得
klassic lsp                        # エディタ用の言語サーバーを起動
klassic dap                        # エディタ用のデバッグアダプターを起動
klassic mcp                        # AI アシスタント用の MCP サーバーを起動
klassic guide                      # 言語ガイドを表示
klassic targets                    # 対応ターゲットを一覧表示
klassic --warn-trust proofs.kl     # 信頼を前提とする証明を報告
klassic --gc=legacy build program.kl -o out   # 従来の GC を使用
```

## Klassic の本

[English](https://klassic.github.io/klassic/) ·
[日本語](https://klassic.github.io/klassic/ja/) ·
[简体中文](https://klassic.github.io/klassic/zh-CN/) ·
[한국어](https://klassic.github.io/klassic/ko/) ·
[Español](https://klassic.github.io/klassic/es/) ·
[Português](https://klassic.github.io/klassic/pt-BR/) ·
[Français](https://klassic.github.io/klassic/fr/) ·
[Deutsch](https://klassic.github.io/klassic/de/) ·
[Русский](https://klassic.github.io/klassic/ru/)

### 実装を詳しく知る

- [ネイティブコンパイル](https://klassic.github.io/klassic/ja/native/building.html)と[言語機能の対応状況](docs/native-coverage.md)
- [コンパイラの構成](docs/architecture-rust.md)から、コンパイルの各段階と 3 種類の実行ファイルの生成方法を確認できます。
- [GC のドキュメント](docs/gc/README.md)には、世代別 GC の実装状況、レイテンシの測定結果、今後の計画をまとめています。

## 開発に参加する

Klassic コンパイラは Rust のワークスペースとして構成されています。リポジトリのルートで次のコマンドを実行すると、ビルド、書式の確認、静的解析、テストができます。

```bash
cargo build
cargo fmt --check
cargo clippy --all-targets --all-features -- -D warnings
cargo test
```

コンパイラを構成するクレートは `crates/`、サンプルプログラムは `test-programs/`、Klassic の本の原稿は `docs/book/` にあります。

## マスコットの Pico

[Pico（ピコ）](docs/book/src/images/pico.png) は北海道のシマエナガです。オレンジ色の羽をよく見ると、Klassic の REPL でおなじみの `>` が隠れています。

## ライセンス

[MIT](LICENSE)
