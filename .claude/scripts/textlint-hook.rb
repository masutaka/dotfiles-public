#!/usr/bin/env ruby

# Claude Code のフックから呼ばれ、Claude が書いた文章を textlint で検査する
# 薄いラッパ。単語は textlint-rule-preset-ai-words-ja、文章の構造は
# @textlint-ja/textlint-rule-preset-ai-writing で検査する。
#
# ルールの設定は同じディレクトリの textlintrc.json に置く。ai-writing の
# ai-tech-writing-guideline は抽象表現まで拾い、文書の 1:1 に集計も出して
# ノイズが多いので切っている。--preset ではルール単位の設定ができない。
#
# Write / Edit は PostToolUse で、書いた Markdown を検査する。Bash で書いた
# 文章は Write / Edit を通らないので、PreToolUse で外に出る直前に検査する。
# 対象は gh pr / gh issue の本文と、git commit でコミットする .md の追加行。
# 本文のファイルを同じコマンドのヒアドキュメントで作るときは、まだファイルが
# ないので、ヒアドキュメントの中身を検査する。git add と同じコマンドで
# commit するときは、まだステージされていないので HEAD と比べる。
#
# ファイル全体ではなく書いた部分だけを検査する。既存の文章への指摘で、
# 頼んでいない修正が始まるのを防ぐため。Bash のコマンドの解析は完全では
# ない。読み取れなかったときは検査せずに通す。
#
# textlint とプリセットは npx で実行する。バージョンは固定しないので、
# min-release-age を満たす最新版が使われる。条件を満たす版がなければ
# npx が失敗し、検査は行われない。
#
# 指摘があれば stderr に出して exit 2 で Claude に返す。npx の失敗など、
# 指摘以外の失敗では Claude Code 側の処理を止めない。
#
# usage: フックから標準入力経由で呼ばれる

require 'json'
require 'open3'
require 'tmpdir'
require_relative 'bash_command'

LINT_ERROR = 1
MAX_FILE_SIZE = 1024 * 1024

# texts は [ラベル, 文章] の配列。指摘があればラベルごとの textlint の出力を、
# なければ nil を返す。npx の起動が重いので、一時ファイルに書いて 1 回で検査する。
def lint(texts)
  texts = texts.reject { |_, text| text.strip.empty? }.uniq { |_, text| text }
  return nil if texts.empty?

  Dir.mktmpdir do |dir|
    files = texts.each_with_index.map do |(label, text), i|
      path = File.join(dir, "#{i}.md")
      File.write(path, text)
      [path, label]
    end

    command = ['npx', '--yes', '-p', 'textlint', '-p', 'textlint-rule-preset-ai-words-ja',
               '-p', '@textlint-ja/textlint-rule-preset-ai-writing',
               'textlint', '--config', File.join(__dir__, 'textlintrc.json'), *files.map(&:first)]

    output, _error, status = begin
      Open3.capture3(*command)
    rescue SystemCallError
      return nil
    end

    # npx 自体の失敗も exit 1 になる。その場合 stdout は空なので、指摘と区別できる。
    return nil unless status.exitstatus == LINT_ERROR && !output.empty?

    files.reduce(output) { |out, (path, label)| out.gsub(path, label) }
  end
end

def written_texts(payload)
  tool_input = payload['tool_input'] || {}
  path = tool_input['file_path'].to_s
  return [] unless File.extname(path) == '.md'

  text = payload['tool_name'] == 'Write' ? tool_input['content'] : tool_input['new_string']
  [[path, text.to_s]]
end

def realpath(path)
  File.realpath(path)
rescue SystemCallError
  nil
end

def inside?(path, *dirs)
  path = realpath(path)
  path && dirs.filter_map { |d| realpath(d) }.any? { |d| path == d || path.start_with?("#{d}/") }
end

# フックは許可の確認より前に動くので、deny ルールで守られた場所や巨大な
# ファイルを読まないよう、読む場所と大きさを絞る。
def readable?(path, *dirs)
  File.file?(path) && File.size(path) <= MAX_FILE_SIZE && inside?(path, *dirs)
end

# cwd のリポジトリでは Claude Code 自身が起動時に git を実行している。それ以外の
# リポジトリでは .git/config の core.fsmonitor や filter で、許可の確認より前に
# 任意のコマンドが動きうる。-c で個別に無効にしても filter はドライバ名ごとの
# 設定なので塞ぎきれない。
def trusted_git_dir?(dir, cwd)
  dir = realpath(dir)
  cwd = realpath(cwd)
  return false unless dir && cwd && inside?(dir, cwd)

  until dir == cwd
    return false if File.exist?(File.join(dir, '.git'))

    dir = File.dirname(dir)
  end
  true
end

def option_value(segment, *names)
  segment.each_with_index do |token, i|
    return segment[i + 1] if names.include?(token)

    long = names.find { |name| name.start_with?('--') && token.start_with?("#{name}=") }
    return token.delete_prefix("#{long}=") if long
  end
  nil
end

# segment が `<command> [-C <dir>] <subcommand>` のとき、subcommand を返す。
# `git log --grep commit` のように、引数に現れた語をサブコマンドと取り違えない。
def subcommand(segment, command)
  return nil unless segment.first == command

  rest = segment.drop(1)
  rest = rest.drop(2) while rest.first == '-C'
  rest.first
end

def gh_texts(command, segment, dir, cwd)
  return [] unless %w[pr issue].include?(segment[1]) && %w[create edit comment review].include?(segment[2])

  texts = []
  body = option_value(segment, '--body', '-b')
  texts << ['--body', body] if body
  file = option_value(segment, '--body-file', '-F')
  return texts if file.nil? || file == '-'

  path = File.expand_path(file, dir)
  if File.file?(path)
    texts << [path, File.read(path)] if readable?(path, cwd, '/tmp', Dir.tmpdir)
  else
    BashCommand.heredoc_bodies(command).each { |b| texts << ["#{file}（ヒアドキュメント）", b] }
  end
  texts
end

def git(dir, *args)
  output, status = Open3.capture2('git', '-C', dir, *args)
  status.success? ? output : ''
end

def added_lines(diff)
  diff.lines.grep(/^\+(?!\+\+)/).map { |l| l.delete_prefix('+') }.join
end

def git_commit_texts(segments, dir)
  add_segment = segments.find { |s| subcommand(s, 'git') == 'add' }
  text =
    if add_segment
      paths = add_segment.drop(2).reject { |t| t.start_with?('-') }
      untracked = git(dir, 'ls-files', '--others', '--exclude-standard', '-z', '--', *paths)
                  .split("\0").select { |f| f.end_with?('.md') && readable?(File.join(dir, f), dir) }
      added_lines(git(dir, 'diff', 'HEAD', '-U0', '--', '*.md')) +
        untracked.map { |f| File.read(File.join(dir, f)) }.join
    else
      added_lines(git(dir, 'diff', '--cached', '-U0', '--', '*.md'))
    end
  [['コミットする .md の追加行', text]]
end

def bash_texts(payload)
  command = payload.dig('tool_input', 'command').to_s
  return [] unless command.match?(/\bgh\s+(pr|issue)\b|\bgit\b.*\bcommit\b/m)

  segments = BashCommand.each_command(BashCommand.tokenize(command))
  cwd = payload['cwd'] || Dir.pwd
  dir = cwd
  segments.flat_map do |segment|
    if segment.first == 'cd' && segment[1]
      dir = File.expand_path(segment[1], dir)
      []
    elsif segment.first == 'gh'
      gh_texts(command, segment, dir, cwd)
    elsif subcommand(segment, 'git') == 'commit'
      git_dir = option_value(segment, '-C')
      git_dir = git_dir ? File.expand_path(git_dir, dir) : dir
      trusted_git_dir?(git_dir, cwd) ? git_commit_texts(segments, git_dir) : []
    else
      []
    end
  end
end

payload = begin
  JSON.parse($stdin.read)
rescue JSON::ParserError
  exit
end

texts, header =
  if payload['tool_name'] == 'Bash'
    [bash_texts(payload), 'Bash で外に出す文章を textlint で検査しました。指摘を直してから実行し直してください。']
  else
    [written_texts(payload), '書いた部分を textlint で検査しました。行番号は書いた部分の中での位置です。']
  end

output = lint(texts)
exit unless output

warn header
warn output
exit 2
