# Copyright (c) 2026 hive-agi
# SPDX-License-Identifier: LicenseRef-MITNC-1.1

require "./crmod/base"
require "./crmod/extensions/*"

module Crmod
  module Math
    # Doubles an integer without any setup.
    def self.twice(value : Int32) : Int32
      value * 2
    end

    def self.nonnegative(value : Int32) : Int32
      raise CustomError.new("negative value") if value < 0
      value
    end

    def self.captions : Array(String)
      ["café ☕", "été 😺"].map { |label| label.upcase }
    end
  end

  def self.sample : Int32
    Math.twice(Counter.new(3).advance(2))
  end
end

# Returns a byte unchanged.
def evidence_identity(n : UInt8) : UInt8
  n
end

# Returns its argument without declaring a type.
def evidence_untyped(n)
  n
end
