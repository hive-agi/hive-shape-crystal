# Copyright (c) 2026 hive-agi
# SPDX-License-Identifier: LicenseRef-MITNC-1.1

module Crmod
  MAX_STEP = 10

  alias Labels = Array(String)

  annotation Example
  end

  enum Direction
    Forward
    Backward
  end

  record Reading, value : Int32

  struct Offset
    getter value : Int32

    def initialize(@value : Int32)
    end
  end

  module Defaults
    extend self

    def offset : Offset
      Offset.new(1)
    end
  end

  class CustomError < Exception
  end

  module Tagged
    def label : String
      "counter"
    end
  end

  class Box(T)
    getter value : T

    def initialize(@value : T)
    end
  end

  class Measurement
    def label : String
      "measurement"
    end
  end

  class BaseCounter
    protected def bounded(step : Int32) : Int32
      step.clamp(0, MAX_STEP)
    end
  end

  @[Example]
  class Counter < BaseCounter
    include Tagged

    property value : Int32

    def initialize(@value : Int32)
    end

    def self.zero : self
      new(0)
    end

    def advance(step : Int32) : Int32
      @value += bounded(step)
    end

    def advance(direction : Direction) : Int32
      @value += direction.forward? ? 1 : -1
    end

    def +(step : Int32) : Int32
      @value + step
    end

    private def inspect_value : Int32
      @value
    end
  end

  macro reading(value)
    Reading.new({{value}})
  end

  lib Native
    fun puts(text : UInt8*) : Int32
  end
end
