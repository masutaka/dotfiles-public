# Claude Code のフックで、Bash の tool_input.command を解析する共通の処理。
# mo-hook.rb と textlint-hook.rb から使う。

require 'shellwords'

module BashCommand
  HEREDOC = /<<-?\s*['"]?(\w+)/
  SEPARATORS = [';', '|', '||', '&&', '&'].freeze

  # heredoc の本文と、それ以外の行に分ける。本文に書かれたコマンド例や
  # 引用符で、無関係なファイルを拾ったりトークン化が壊れたりするのを防ぐ。
  def self.split_heredocs(command)
    kept = []
    bodies = []
    delimiter = nil

    command.each_line(chomp: true) do |line|
      if delimiter
        if line.strip == delimiter
          delimiter = nil
        else
          bodies.last << line << "\n"
        end
      else
        kept << line
        delimiter = line[HEREDOC, 1]
        bodies << +'' if delimiter
      end
    end

    [kept.join("\n"), bodies]
  end

  def self.heredoc_bodies(command)
    split_heredocs(command).last
  end

  # Shellwords は改行を単なる空白として扱うため、コマンドの境界が消える。
  # 行継続を繋いだうえで、残る改行を区切りに置き換えておく。
  def self.tokenize(command)
    Shellwords.split(split_heredocs(command).first.gsub(/\\\n/, ' ').gsub("\n", ' ; '))
  rescue ArgumentError
    []
  end

  # ; や | で区切られたコマンド単位に分ける。
  def self.each_command(tokens)
    tokens.chunk { |token| SEPARATORS.include?(token) }
          .reject { |separator, _| separator }
          .map { |_, segment| segment }
  end
end
