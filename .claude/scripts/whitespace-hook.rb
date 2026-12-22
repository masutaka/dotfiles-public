#!/usr/bin/env ruby

# Claude Code の PostToolUse フックから呼ばれ、Claude が書いたテキストの
# 行末の空白とタブを除き、ファイルの終端を改行にする。
#
# ファイル全体ではなく書いた部分だけを直す。既存の行まで直すと、頼んでいない
# 差分が混ざるため。Write はファイル全体、Edit は new_string の部分が対象。
# 終端の改行は、Write か、Edit の new_string がファイルの末尾にあるときだけ足す。
#
# 行末の空白に意味があるパッチと、NUL を含むバイナリは触らない。
#
# usage: フックから標準入力経由で呼ばれる

require 'json'

MAX_FILE_SIZE = 1024 * 1024
SKIP_EXTENSIONS = %w[.patch .diff].freeze

def strip_trailing(text)
  text.gsub(/[ \t]+$/, '')
end

def ensure_final_newline(text)
  text.empty? || text.end_with?("\n") ? text : "#{text}\n"
end

def fix(content, payload)
  tool_input = payload['tool_input'] || {}
  return ensure_final_newline(strip_trailing(content)) if payload['tool_name'] == 'Write'

  written = tool_input['new_string'].to_s
  return content if written.empty? || !content.include?(written)

  at_end = content.end_with?(written)
  # new_string は行の途中で終わることがある。末尾の空白は、ファイル上で行末に
  # 当たるときだけ除く。
  inner = written.gsub(/[ \t]+(?=\n)/, '')
  content = content.gsub(/#{Regexp.escape(written)}(?=(\n|\z)|)/) { $1 ? strip_trailing(inner) : inner }
  at_end ? ensure_final_newline(content) : content
end

payload = begin
  JSON.parse($stdin.read)
rescue JSON::ParserError
  exit
end

path = payload.dig('tool_input', 'file_path').to_s
exit unless File.file?(path) && File.size(path) <= MAX_FILE_SIZE
exit if SKIP_EXTENSIONS.include?(File.extname(path))

content = File.binread(path)
exit if content.include?("\0")

content.force_encoding(Encoding::UTF_8)
exit unless content.valid_encoding?

fixed = fix(content, payload)
exit if fixed == content

File.write(path, fixed)
# 直したことを伝えないと、Claude が手元の内容のまま次の Edit を試みて失敗する
puts JSON.generate(
  hookSpecificOutput: {
    hookEventName: 'PostToolUse',
    additionalContext: "#{path} の行末の空白または終端の改行をフックで直しました。"
  }
)
