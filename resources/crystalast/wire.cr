# Copyright (c) 2026 hive-agi
# SPDX-License-Identifier: LicenseRef-MITNC-1.1

module CrystalAST
  class Wire
    def initialize(@io : IO, source = "", @positions = true)
      @lines = source.split('\n')
      @wide_columns = {} of Int32 => Array(Int32)
    end

    def write(value : String)
      unless value.valid_encoding?
        @io << "{:bytes \"" << value.to_slice.hexstring << "\"}"
        return
      end
      @io << '"'
      value.each_char do |char|
        case char
        when '"'  then @io << %q(\")
        when '\\' then @io << %q(\\)
        when .ascii_control?
          @io << "\\u" << char.ord.to_s(16).rjust(4, '0')
        else
          @io << char
        end
      end
      @io << '"'
    end

    def write(value : Char)
      write(value.to_s)
    end

    def write(value : Int32 | Int64 | UInt32 | UInt64 | Bool | Nil)
      @io << (value.nil? ? "nil" : value.to_s)
    end

    def write(value : Enum)
      @io << ':' << value.to_s.split(" | ").map(&.underscore.gsub('_', '-')).join('+')
    end

    def write(value : Array)
      @io << '['
      value.each_with_index do |item, index|
        @io << ' ' unless index == 0
        write(item)
      end
      @io << ']'
    end

    def write(value : Hash)
      @io << '{'
      value.each_with_index do |(key, item), index|
        @io << ' ' unless index == 0
        write(key)
        @io << ' '
        write(item)
      end
      @io << '}'
    end

    def write(value : Tuple)
      @io << '['
      value.each do |item|
        write(item)
        @io << ' '
      end
      @io << ']'
    end

    def write(value : Crystal::HashLiteral::Entry | Crystal::NamedTupleLiteral::Entry)
      write({key: value.key, value: value.value})
    end

    def write(value : NamedTuple)
      @io << '{'
      value.each do |key, item|
        field(key.to_s.underscore.gsub('_', '-'), item)
      end
      @io << '}'
    end

    def write(node : Crystal::ASTNode)
      @io << "{:t :" << node.class.class_desc.underscore.gsub('_', '-')
      if @positions && (start = node.location)
        if start.line_number > 0 && start.column_number > 0
          @io << " :span [" << start.line_number << ' ' << column(start.line_number, start.column_number)
          if (stop = node.end_location) && stop.line_number > 0 && stop.column_number > 0
            @io << ' ' << stop.line_number << ' ' << column(stop.line_number, stop.column_number + 1)
          end
          @io << ']'
        end
      end
      if @positions && (name = node.name_location) && (length = name_length(node, name))
        @io << " :name-span [" << name.line_number << ' ' << column(name.line_number, name.column_number)
        @io << ' ' << column(name.line_number, name.column_number + length) << ']'
      end
      node.crystalast_fields(self)
      @io << '}'
    end

    def node_field(node, key, value)
      return if !@positions && key == "has-parentheses" && node.is_a?(Crystal::Call)
      field(key, value)
    end

    def field(key, value)
      return if value.nil? || value == false
      return if value.is_a?(Array) && value.empty?
      if key == "value" && value.is_a?(String) && !value.valid_encoding?
        @io << " :bytes \"" << value.to_slice.hexstring << '"'
      else
        @io << " :" << key << ' '
        write(value)
      end
    end

    def column(line, col)
      text = @lines[line - 1]? if line > 0
      return col unless text && !text.ascii_only?
      offsets = @wide_columns[line] ||= begin
        widths = [1]
        text.each_char { |char| widths << widths.last + (char.ord > 0xffff ? 2 : 1) }
        widths
      end
      offsets[col - 1]? || offsets.last + col - offsets.size
    end

    private def name_length(node, location)
      return unless location.line_number > 0 && location.column_number > 0
      text = @lines[location.line_number - 1]?
      return unless text
      name = case node
             when Crystal::OpAssign then node.op
             else
               {% begin %}
                 case node
                 {% for type in Crystal::ASTNode.all_subclasses.reject(&.abstract?) %}
                   when {{type}}
                     {% if type.has_method?(:name) %}
                       spelling(node.name)
                     {% end %}
                 {% end %}
                 end
               {% end %}
             end
      return unless name && !name.empty?
      # The compiler also assigns locations to synthesized names. Do not turn
      # those into rename sites unless the spelling is actually present.
      start = location.column_number - 1
      return name.size if text[start, name.size]? == name
      if node.is_a?(Crystal::Call) && node.name.ends_with?('=') && node.name_size > 0
        return node.name_size if text[start, node.name_size]? == name[0, node.name_size]
      end
    end

    private def spelling(value : String)
      value
    end

    private def spelling(value : Crystal::Path)
      (value.global? ? "::" : "") + value.names.join("::")
    end

    private def spelling(value)
      nil
    end
  end
end
