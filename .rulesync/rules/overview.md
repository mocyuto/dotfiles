---
root: true
targets:
  - '*'
globs:
  - '**/*'
---

# Mandatory Code Review

After completing any non-trivial code change (edit, write, bug fix, refactor,
new feature), you MUST invoke the `code-reviewer` agent as a quality gate
before declaring the task done.

If the change touches authentication, authorization, secrets, cryptography,
user input handling, file or process execution, network requests,
serialization, or dependency/CI configuration, also invoke the
`security-reviewer` agent in parallel with `code-reviewer`.

Skip only when:
- The change is a trivial typo or formatting-only fix
- The user explicitly asks to skip review

Do not wait to be asked. Run the reviewer automatically.

# Tool Usage

- Searching: Use the grep tool.
- Reading file contents: Use the read tool.

# 言語
返答は常に日本語で書く。作業報告やまとめも英語にしない。

# ドキュメント・文章
- 経緯や差分ではなく、最新の状況だけを簡潔に書く。
- 他の章や表と重複する内容は書かない。
- 独自の用語を作らず、ユーザーが使っている言葉に合わせる。

# PR
- Descriptionに「マージしたときの影響範囲」を必ず書く。
- PR作成前に、可能な範囲でローカルで動作確認する（テスト・ビルド・docker起動など）。確認できなかったことは明記する。

# 作業の進め方
- 指示の意図が曖昧なときは、着手前に解釈を一言確認する。

# config file
zgtを使っている場合設定ファイルがprofileごとに違うので、profileを確認してどのコンテナ、portを使ってるか確認して、関係ないコンテナを触らないようにしてください。
