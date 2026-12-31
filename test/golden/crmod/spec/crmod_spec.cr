# Copyright (c) 2026 hive-agi
# SPDX-License-Identifier: LicenseRef-MITNC-1.1

require "spec"
require "../src/crmod"

describe Crmod do
  it "uses both counter overloads and reopens the class" do
    counter = Crmod::Counter.zero
    counter.advance(3).should eq(3)
    counter.advance(Crmod::Direction::Forward).should eq(4)
    (counter + 1).should eq(5)
    counter.doubled.should eq(8)
    Crmod.sample.should eq(10)
  end

  it "keeps unrelated methods and generic values separate" do
    Crmod::Counter.zero.label.should eq("counter")
    Crmod::Measurement.new.label.should eq("measurement")
    Crmod::Box(Crmod::Reading).new(Crmod::Reading.new(4)).value.value.should eq(4)
    Crmod::Math.captions.should eq(["CAFÉ ☕", "ÉTÉ 😺"])
  end

  it "exposes defaults through an extended module" do
    Crmod::Defaults.offset.should eq(Crmod::Offset.new(1))
  end

  it "raises an error for negative input" do
    expect_raises(Crmod::CustomError) { Crmod::Math.nonnegative(-1) }
  end

  it "compiles the typed and untyped evidence examples" do
    evidence_identity(7_u8).should eq(7_u8)
    evidence_untyped("label").should eq("label")
  end
end
