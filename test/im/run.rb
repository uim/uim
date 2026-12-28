#!/usr/bin/env ruby
#
# Copyright (c) 2026 uim Project https://github.com/uim/uim
#
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions
# are met:
#
# 1. Redistributions of source code must retain the above copyright
#    notice, this list of conditions and the following disclaimer.
# 2. Redistributions in binary form must reproduce the above copyright
#    notice, this list of conditions and the following disclaimer in the
#    documentation and/or other materials provided with the distribution.
# 3. Neither the name of authors nor the names of its contributors
#    may be used to endorse or promote products derived from this software
#    without specific prior written permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS ``AS
# IS'' AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO,
# THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
# PURPOSE ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT HOLDERS OR
# CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL,
# EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO,
# PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS;
# OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY,
# WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR
# OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF
# ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

$VERBOSE = true

require "test/unit"

# IM_TEST_SHARD such as "2/16" runs only the second of 16 parts of the
# tests, so that the parts can run in parallel.
index, count = ENV.fetch("IM_TEST_SHARD", "1/1").split("/").collect {|n| Integer(n, 10)}

# These tests share files: Anthy may use ~/.anthy/, and wineime uses the
# Wine prefix of WINEIME_TEST_WINEPREFIX. Each of them is kept in one part
# so that its tests don't run in parallel. This matches the names of both
# the files and the classes.
SERIAL_TESTS = /anthy|wineime/i

runner = Test::Unit::AutoRunner.new(true)
runner.base = __dir__
# The order has to be the same in all parts, but the one of the files in
# a directory isn't guaranteed. SERIAL_TESTS come first so that the other
# tests are assigned to the other parts.
runner.default_test_paths = Dir.glob("test-*.rb", base: __dir__).sort_by do |path|
  [path.match?(SERIAL_TESTS) ? 0 : 1, path]
end
runner.prepare
runner.process_args(ARGV)

# This comes after the filters of the options such as --name, so that
# only the tests that they select are counted.
n_tests = Hash.new(0)
# Each test is assigned to the part that has the fewest tests.
sizes = Array.new(count, 0)
parts = Hash.new {|hash, key| hash[key] = sizes.index(sizes.min)}
runner.filters << lambda do |test|
  part = parts[test.class.name[SERIAL_TESTS] || test.name]
  sizes[part] += 1
  in_this_part = part == index - 1
  n_tests[in_this_part] += 1
  in_this_part
end

passed = runner.run
# test-unit fails without tests, but they may be only in the other parts.
passed = true if n_tests[true].zero? and n_tests[false].positive?
exit(passed)
