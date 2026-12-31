# Copyright (c) 2026 hive-agi
# SPDX-License-Identifier: LicenseRef-MITNC-1.1

require "compiler/crystal/syntax"
require "compiler/crystal/tools/formatter"
require "./wire"
require "./data"
require "./rebuild"
require "./nodes"

module CrystalAST
  def self.parse(source, filename = nil)
    parser = Crystal::Parser.new(source)
    parser.wants_doc = true
    parser.filename = filename
    parser.parse
  end

  def self.answer(io : IO, source : String, command : String, file : String? = nil)
    wire = Wire.new(io, source)
    unless source.valid_encoding?
      refusal(io, wire, file, :encoding, "Source is not valid UTF-8")
      return
    end
    begin
      value = command == "format" ? Crystal.format(source, file) : parse(source, file)
    rescue ex : Crystal::SyntaxException
      io << '{'
      wire.field("file", file)
      io << " :error :crystal/syntax"
      wire.field("reason", ex.message || "Invalid Crystal syntax")
      wire.field("line", ex.line_number)
      wire.field("col", wire.column(ex.line_number, ex.column_number))
      io << "}\n"
      return
    rescue ex : Exception
      refusal(io, wire, file, :"parser-crash", ex.message || ex.class.name)
      return
    end
    io << '{'
    wire.field("file", file)
    wire.field("ok", value)
    io << "}\n"
  end

  def self.refusal(io, wire, file, kind, reason)
    io << '{'
    wire.field("file", file)
    io << " :error :crystal/" << kind
    wire.field("reason", reason)
    io << "}\n"
  end

  def self.answer_file(io : IO, file : String)
    source = File.read(file)
    answer(io, source, "ast", file)
  rescue ex : File::Error
    wire = Wire.new(io)
    io << '{'
    wire.field("file", file)
    io << " :error :crystal/file"
    wire.field("reason", ex.message || "Cannot read source file")
    io << "}\n"
  end
end

case command = ARGV.first?
when "ast", "format"
  CrystalAST.answer(STDOUT, STDIN.gets_to_end, command.not_nil!)
when "ast-files"
  STDIN.each_line { |path| CrystalAST.answer_file(STDOUT, path) }
when "vocab"
  CrystalAST.vocabulary(STDOUT)
when "render"
  CrystalAST.render_answer(STDOUT, STDIN.gets_to_end)
else
  STDERR.puts "Usage: crystalast ast|ast-files|format|vocab|render"
  exit 64
end
