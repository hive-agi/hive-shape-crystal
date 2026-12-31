# Copyright (c) 2026 hive-agi
# SPDX-License-Identifier: LicenseRef-MITNC-1.1

module CrystalAST
  struct Data
    alias Scalar = Nil | Bool | Int64 | String | SymbolValue
    alias Raw = Scalar | Array(Data) | Hash(String, Data)
    record SymbolValue, name : String
    getter raw : Raw

    def initialize(@raw)
    end

    def keyword
      @raw.as(SymbolValue).name
    end

    def string
      @raw.as(String)
    end

    def integer
      @raw.as(Int64)
    end

    def array
      @raw.as(Array(Data))
    end

    def object
      @raw.as(Hash(String, Data))
    end
  end

  class DataReader
    def initialize(@io : IO)
      @next = @io.read_char
    end

    def read : Data
      value = value_at_cursor(0)
      skip_space
      raise ArgumentError.new("Unexpected trailing EDN") if @next
      value
    end

    private def advance
      current = @next
      @next = @io.read_char
      current
    end

    private def skip_space
      while (char = @next) && (char.whitespace? || char == ',')
        advance
      end
    end

    private def token
      String.build do |io|
        while (char = @next) && !char.whitespace? && !",{}[]\"".includes?(char)
          io << advance
        end
      end
    end

    private def consume(expected : Char)
      raise ArgumentError.new("Expected #{expected.inspect} in EDN") unless advance == expected
    end

    private def unicode_unit
      digits = String.build { |io| 4.times { io << (advance || raise ArgumentError.new("Incomplete Unicode escape")) } }
      digits.to_i(16)
    end

    private def unicode_char
      first = unicode_unit
      if 0xd800 <= first <= 0xdbff
        consume('\\')
        consume('u')
        second = unicode_unit
        raise ArgumentError.new("Invalid Unicode surrogate pair") unless 0xdc00 <= second <= 0xdfff
        (0x10000 + ((first - 0xd800) << 10) + second - 0xdc00).chr
      elsif 0xdc00 <= first <= 0xdfff
        raise ArgumentError.new("Unpaired Unicode surrogate")
      else
        first.chr
      end
    end

    private def string
      consume('"')
      String.build do |io|
        until @next == '"'
          char = advance || raise ArgumentError.new("Unclosed EDN string")
          if char == '\\'
            char = case advance
                   when '"'  then '"'
                   when '\\' then '\\'
                   when 'n'  then '\n'
                   when 'r'  then '\r'
                   when 't'  then '\t'
                   when 'b'  then '\b'
                   when 'f'  then '\f'
                   when 'u'  then unicode_char
                   else           raise ArgumentError.new("Invalid EDN escape")
                   end
          end
          io << char
        end
        consume('"')
      end
    end

    private def value_at_cursor(depth) : Data
      raise ArgumentError.new("EDN tree is too deeply nested") if depth > 512
      skip_space
      case @next
      when '"' then Data.new(string)
      when ':'
        advance
        Data.new(Data::SymbolValue.new(token))
      when '['
        advance
        array = [] of Data
        skip_space
        until @next == ']'
          array << value_at_cursor(depth + 1)
          skip_space
        end
        consume(']')
        Data.new(array)
      when '{'
        advance
        object = {} of String => Data
        skip_space
        until @next == '}'
          key = value_at_cursor(depth + 1)
          name = key.raw.is_a?(String) ? "\"#{key.string}" : key.keyword
          raise ArgumentError.new("Duplicate EDN field: #{name}") if object.has_key?(name)
          object[name] = value_at_cursor(depth + 1)
          skip_space
        end
        consume('}')
        Data.new(object)
      else
        case word = token
        when "nil"   then Data.new(nil)
        when "true"  then Data.new(true)
        when "false" then Data.new(false)
        else
          number = word.to_i64?
          raise ArgumentError.new("Unexpected EDN token: #{word.inspect}") unless number
          Data.new(number)
        end
      end
    end
  end
end
