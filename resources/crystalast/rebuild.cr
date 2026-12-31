# Copyright (c) 2026 hive-agi
# SPDX-License-Identifier: LicenseRef-MITNC-1.1

module CrystalAST
  module Rebuild
    extend self

    def node(data : Data) : Crystal::ASTNode
      fields = data.object
      kind = fields.fetch("t") { raise ArgumentError.new("Missing AST node kind") }.keyword
      {% begin %}
        case kind
        {% for type in Crystal::ASTNode.all_subclasses.reject(&.abstract?) %}
          when {{type.name.split("::").last}}.underscore.gsub('_', '-')
            {{type}}.crystalast_rebuild(fields)
        {% end %}
        else
          raise ArgumentError.new("Unknown AST node kind #{kind.inspect}")
        end
      {% end %}
    end

    def string_value(fields : Hash(String, Data)) : String
      if bytes = fields["bytes"]?
        raise ArgumentError.new("Both :value and :bytes are present") if fields.has_key?("value")
        return from_hex(bytes)
      end
      fields.fetch("value") { raise ArgumentError.new("Missing :value or :bytes") }.string
    end

    def from_hex(value : Data) : String
      hex = value.string
      raise ArgumentError.new("Expected lowercase byte pairs") unless /\A(?:[0-9a-f]{2})+\z/.matches?(hex)
      String.new(hex.hexbytes)
    end

    def string(data : Data) : String
      data.raw.is_a?(String) ? data.string : from_hex(data.object["bytes"])
    end

    def decode(data : Data, type : T.class) : T forall T
      {% if T.union? %}
        {% for member in T.union_types %}
          {% if member == Nil %}
            return nil if data.raw.nil?
          {% elsif member <= Crystal::ASTNode %}
            if data.raw.is_a?(Hash) && data.object.has_key?("t")
              value = node(data)
              return value if value.is_a?({{member}})
            end
          {% elsif member <= String %}
            return string(data) if data.raw.is_a?(String) || (data.raw.is_a?(Hash) && data.object.has_key?("bytes"))
          {% elsif member <= Int %}
            return {{member}}.new(data.integer) if data.raw.is_a?(Int64)
          {% elsif member <= Array %}
            return decode(data, {{member}}) if data.raw.is_a?(Array)
          {% elsif member <= Hash || member == Crystal::HashLiteral::Entry || member == Crystal::NamedTupleLiteral::Entry %}
            return decode(data, {{member}}) if data.raw.is_a?(Hash)
          {% elsif member <= Enum %}
            return decode(data, {{member}}) if data.raw.is_a?(Data::SymbolValue)
          {% else %}
            {% raise "Unhandled Crystal AST union member #{member} in #{T}" %}
          {% end %}
        {% end %}
        raise ArgumentError.new("Invalid #{T} AST field")
      {% elsif T <= Crystal::ASTNode %}
        node(data).as(T)
      {% elsif T <= Bool %}
        data.raw.as(Bool)
      {% elsif T <= Int %}
        T.new(data.integer)
      {% elsif T <= String %}
        string(data)
      {% elsif T <= Char %}
        str = data.string
        raise ArgumentError.new("Expected one character") unless str.size == 1
        str[0]
      {% elsif T <= Enum %}
        names = data.keyword.split('+')
        names.reduce(T.new(0)) do |acc, name|
          value = T.values.find { |v| v.to_s.underscore.gsub('_', '-') == name }
          raise ArgumentError.new("Unknown #{T} member #{name.inspect}") unless value
          T.new(acc.value | value.value)
        end
      {% elsif T <= Array %}
        data.array.map { |item| decode(item, {{T.type_vars[0]}}) }
      {% elsif T <= Hash %}
        data.object.to_h { |key, item| {key.to_i, decode(item, {{T.type_vars[1]}})} }
      {% elsif T == Crystal::HashLiteral::Entry %}
        Crystal::HashLiteral::Entry.new(node(data.object["key"]), node(data.object["value"]))
      {% elsif T == Crystal::NamedTupleLiteral::Entry %}
        Crystal::NamedTupleLiteral::Entry.new(data.object["key"].string, node(data.object["value"]))
      {% else %}
        {% raise "Unhandled reflected Crystal AST field #{T}" %}
      {% end %}
    end

    def field(value : Data?, name : String, type : T.class) : T forall T
      if value
        return decode(value, type)
      end
      {% if T.nilable? %}
        nil
      {% elsif T <= Bool %}
        false
      {% elsif T <= Array %}
        T.new
      {% else %}
        raise ArgumentError.new("Missing AST field :#{name}")
      {% end %}
    end
  end

  class DataPrinter < Crystal::ToSVisitor
    def visit(node : Crystal::StringLiteral)
      return super if node.value.valid_encoding?
      @str << '"'
      node.value.to_slice.each { |byte| @str << "\\x" << byte.to_s(16).rjust(2, '0') }
      @str << '"'
      false
    end

    def visit(node : Crystal::VisibilityModifier)
      # The parser attaches the same doc to both the wrapper and expression.
      # Emit the wrapper's doc only, before the visibility keyword.
      doc = node.exp.doc
      node.exp.doc = nil if doc == node.doc
      super
    ensure
      node.exp.doc = doc
    end
  end

  def self.canonical(node : Crystal::ASTNode)
    String.build { |io| Wire.new(io, positions: false).write(node) }
  end

  def self.reparse_like(node : Crystal::ASTNode, text : String)
    case node
    when Crystal::Union, Crystal::Generic, Crystal::ProcNotation, Crystal::Metaclass, Crystal::Self
      wrapper = parse("def crystalast_type__(x : #{text}); end").as(Crystal::Def)
      wrapper.args.first.restriction.not_nil!
    else
      parse(text)
    end
  end

  def self.render_answer(io : IO, source : String)
    wire = Wire.new(io)
    unless source.valid_encoding?
      refusal(io, wire, nil, :encoding, "AST data is not valid UTF-8")
      return
    end
    begin
      input = DataReader.new(IO::Memory.new(source)).read
      node = Rebuild.node(input)
      name = input.object["name"]?.try(&.raw.as?(String)) || node.class.class_desc
      expected = canonical(node)
      text = String.build { |output| node.accept(DataPrinter.new(output, emit_doc: true)) }
      unless expected == canonical(reparse_like(node, text))
        refusal(io, wire, nil, :render, "Crystal printer changed the reflected syntax for #{name}")
        return
      end
    rescue ex : Exception
      refusal(io, wire, nil, :render, "#{name || "AST"}: #{ex.message || ex.class.name}")
      return
    end
    io << '{'
    wire.field("ok", text)
    io << "}\n"
  end
end
