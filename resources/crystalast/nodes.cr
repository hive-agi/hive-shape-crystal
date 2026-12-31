# Copyright (c) 2026 hive-agi
# SPDX-License-Identifier: LicenseRef-MITNC-1.1

module CrystalAST
  macro reflect_nodes
    {% begin %}
      {% omit = %w(location end_location name_location else_location when_location end_line name_size call expansion) %}
      class ::Crystal::ASTNode
        abstract def crystalast_fields(wire : ::CrystalAST::Wire)
      end

      {% for type in Crystal::ASTNode.all_subclasses.reject(&.abstract?) %}
        class ::{{type}}
          def crystalast_fields(wire : ::CrystalAST::Wire)
            {% verbatim do %}
              {% for field in @type.instance_vars %}
                {% unless OMIT.includes?(field.name.stringify) || field.type.union_types.any? { |member| member == Crystal::Location } %}
                  wire.node_field(self, {{field.name.stringify.gsub(/_/, "-")}}, @{{field.name}})
                {% end %}
              {% end %}
            {% end %}
          end
          private OMIT = {{omit}}

          def self.crystalast_rebuild(fields : Hash(String, ::CrystalAST::Data))
            instance = allocate
            instance.crystalast_load(fields)
            instance
          end

          protected def crystalast_load(fields : Hash(String, ::CrystalAST::Data))
            {% verbatim do %}
              {% for field in @type.instance_vars %}
                {% unless OMIT.includes?(field.name.stringify) || field.type.union_types.any? { |member| member == Crystal::Location } %}
                  {% key = field.name.stringify.gsub(/_/, "-") %}
                  {% if key == "value" && field.type == String %}
                    @{{field.name}} = ::CrystalAST::Rebuild.string_value(fields)
                  {% elsif field.has_default_value? %}
                    if value = fields[{{key}}]?
                      @{{field.name}} = ::CrystalAST::Rebuild.decode(value, ::Union(typeof(@{{field.name}})))
                    end
                  {% else %}
                    @{{field.name}} = ::CrystalAST::Rebuild.field(fields[{{key}}]?, {{key}}, ::Union(typeof(@{{field.name}})))
                  {% end %}
                {% end %}
              {% end %}
            {% end %}
          end
        end
      {% end %}

      def self.vocabulary(io : IO)
        io << "{:nodes {"
        {% for type in Crystal::ASTNode.all_subclasses.reject(&.abstract?).sort_by(&.name) %}
          io << ':' << {{type.name.split("::").last}}.underscore.gsub('_', '-') << " ["
          {{type}}.crystalast_field_names(io)
          io << "] "
        {% end %}
        io << "} :unsupported []}\n"
      end

      {% for type in Crystal::ASTNode.all_subclasses.reject(&.abstract?) %}
        class ::{{type}}
          def self.crystalast_field_names(io : IO)
            {% verbatim do %}
              {% for field in @type.instance_vars %}
                {% unless OMIT.includes?(field.name.stringify) || field.type.union_types.any? { |member| member == Crystal::Location } %}
                  io << ':' << {{field.name.stringify.gsub(/_/, "-")}} << ' '
                  {% if field.name.stringify == "value" && field.type == String %}
                    io << ":bytes "
                  {% end %}
                {% end %}
              {% end %}
            {% end %}
          end
        end
      {% end %}
    {% end %}
  end
end

module CrystalAST
  reflect_nodes
end
