# Copyright (c) 2026-2027 uim Project https://github.com/uim/uim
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

require "socket"
require "tmpdir"

require_relative "im-driver"

module SKKFixture
  DICTIONARY_TEXT = <<~DICTIONARY
    ;; okuri-ari entries.
    かんj /感/[じ/感/]/
    #ねんぶr /#1年振/
    ;; okuri-nasi entries.
    #-# /#4#1番地/#4#1丁目/
    #がつ /月/
    125 /東京都葛飾区/
    130 /東京都墨田区/墨田区/
    p# /#4/#4役所/
    あか /赤/
    あと /後/
    あんぜん /安全/
    か /蚊/
    かいだて /階建/
    かな /仮名/
    かんじ /漢字/幹事/
    きせつ /季節/
    さんか /参加/
    さんかん /参観/
    さんこう /参考/
    さんせい /賛成/
    ちゃわん /茶碗/
  DICTIONARY
end

# Stands in for skkserv. It answers lookups ("1") and completions ("4")
# from SKKFixture::DICTIONARY_TEXT. skkserv uses EUC-JP.
class FakeSKKServer
  DICTIONARY = SKKFixture::DICTIONARY_TEXT.lines.filter_map do |line|
    next if line.start_with?(";")
    reading, candidates = line.chomp.split(" /", 2)
    [reading, candidates.delete_suffix("/").split("/")]
  end.to_h

  def start
    @server = TCPServer.new("127.0.0.1", 0)
    @thread = Thread.new do
      loop do
        socket = @server.accept
        Thread.new(socket) {|client| serve(client)}
      end
    end
  end

  def port
    @server.addr[1]
  end

  def stop
    @thread.kill
    @server.close
  end

  private
  def serve(socket)
    socket.each_line do |line|
      request = line.force_encoding("EUC-JP").encode("UTF-8").strip
      socket.write(respond(request).encode("EUC-JP"))
    end
  ensure
    socket.close
  end

  def respond(request)
    command = request[0]
    key = request[1..]
    if command == "1" && DICTIONARY.key?(key)
      "1/#{DICTIONARY[key].join("/")}/\n"
    elsif command == "4"
      matches = DICTIONARY.keys.select {|reading| reading.start_with?(key)}
      matches.empty? ? "4\n" : "1/#{matches.join("/")}/\n"
    else
      "4\n"
    end
  end
end

class SKKTest < Test::Unit::TestCase
  include IMDriver::PreeditAttribute

  def setup
    omit("skk isn't enabled") unless IMDriver.available?("skk")
    # It's used only when skkserv_scheme is used.
    @server = FakeSKKServer.new
    @server.start
    begin
      Dir.mktmpdir do |dir|
        dictionary = File.join(dir, "SKK-JISYO")
        # SKK dictionaries are in EUC-JP by default.
        File.write(dictionary, SKKFixture::DICTIONARY_TEXT.encode("EUC-JP"))
        # The personal dictionaries are written to DIR.
        @driver = IMDriver.new("skk", <<~SCHEME)
          (require-module "skk")
          (set! skk-dic-file-name "#{dictionary}")
          (set! skk-personal-dic-filename "#{dir}/skk-jisyo")
          (set! skk-uim-personal-dic-filename "#{dir}/skk-uim-jisyo")
          #{scheme}
        SCHEME
        begin
          @driver.start
          # Turn it on.
          @driver.press("S-space")
          yield
        ensure
          @driver.stop
        end
      end
    ensure
      @server.stop
    end
  end

  # Additional configuration evaluated after skk is loaded.
  def scheme
    ""
  end

  def test_hiragana
    @driver.type("kanji")
    assert_equal(["か", "ん", "じ"], @driver.commits)
  end

  def test_preedit
    @driver.type("Kanji")
    assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かんじ"]],
                 preedit)
  end

  def test_convert
    @driver.type("Kanji")
    @driver.press("space")
    assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "漢字"]],
                 preedit)
  end

  def test_control_key_in_kanji_state
    @driver.type("K")
    @driver.press("C-a")
    @driver.type("a")
    assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "か"]],
                 preedit)
  end

  def test_control_shift_key_in_kanji_state
    @driver.type("Kan")
    @driver.press("C-S-J")
    @driver.type("ji")
    assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かんじ"]],
                 preedit)
  end

  def test_control_key_in_latin_conversion
    @driver.type("/ab")
    @driver.press("C-a")
    @driver.type("c")
    assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "abc"]],
                 preedit)
  end

  def test_arrow_key_in_okuri_state
    @driver.type("KanJ")
    @driver.press("left")
    @driver.type("i")
    assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "感"], [UNDERLINE, "じ"]],
                 preedit)
  end

  def test_backspace_in_okuri_state
    @driver.type("KanJy")
    @driver.press("backspace")
    assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かん"], [UNDERLINE, "*"], [UNDERLINE, "j"]],
                 preedit)
  end

  def test_backspace_after_sokuon
    @driver.type("ITt")
    @driver.press("backspace")
    assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "い"], [UNDERLINE, "*っ"]],
                 preedit)
  end

  def test_backspace_to_head
    @driver.type("KanJ")
    @driver.press("backspace")
    assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かん"]],
                 preedit)
  end

  def test_backspace_sokuon
    @driver.type("ITt")
    @driver.press("backspace", "backspace")
    assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "い"]],
                 preedit)
  end

  def test_next_candidate
    @driver.type("Kanji")
    @driver.press("space", "space")
    assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "幹事"]],
                 preedit)
  end

  def test_all_candidates_purged
    # Learn and purge both 漢字 and 幹事.
    commit_kana("kanji")
    @driver.type("Kanji")
    @driver.press("space", "space", "return")
    2.times {purge_kana("kanji")}
    # Restart to load the purged words from the personal dictionary.
    @driver.stop
    @driver.start
    @driver.press("S-space")
    @driver.type("Kanji")
    @driver.press("space")
    assert_equal([
                   [UNDERLINE, "▼"],
                   [UNDERLINE, "かんじ"],
                   [UNDERLINE, "【"],
                   [UNDERLINE, "】"],
                 ],
                 preedit)
  end

  def test_purged_unlearned_candidate
    # Purge 漢字 without learning it.
    purge_kana("kanji")
    # Restart to check that it's saved to the personal dictionary.
    @driver.stop
    @driver.start
    @driver.press("S-space")
    @driver.type("Kanji")
    @driver.press("space")
    assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "幹事"]],
                 preedit)
  end

  def test_commit
    @driver.type("Kanji")
    @driver.press("space", "space", "return")
    assert_equal([["幹事"], []],
                 [@driver.commits, preedit])
  end

  data("katakana" => ["q", ["カ", "ナ"]],
       "halfwidth katakana" => ["C-q", ["ｶ", "ﾅ"]],
       "wide latin" => ["S-l", ["ｋ", "ａ", "ｎ", "ａ"]])
  def test_mode(data)
    key, expected = data
    @driver.press(key)
    @driver.type("kana")
    assert_equal(expected, @driver.commits)
  end

  data("AZIK" => ["azik", "kzkq", ["かん", "かい"]],
       "ACT" => ["act", "kanji", ["うん", "あ", "ねん", "い"]],
       "KZIK" => ["kzik", "kzkq", ["かん", "かい"]])
  def test_input_rule(data)
    rule, keys, expected = data
    @driver.activate("action_skk_#{rule}")
    @driver.type(keys)
    assert_equal(expected, @driver.commits)
  end

  sub_test_case("registration") do
    def test_cancel
      @driver.type("Kanji")
      @driver.press("space", "space", "space", "C-g")
      assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "幹事"]],
                   preedit)
    end

    sub_test_case("skk-candidate-selection-style: 'uim") do
      def scheme
        super + <<~SCHEME
          (set! skk-candidate-selection-style 'uim)
        SCHEME
      end

      def test_cancel_then_back_to_head
        @driver.type("Kanji")
        @driver.press("space", "space", "space", "C-g", "x", "x")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かんじ"]],
                     preedit)
      end
    end
  end

  sub_test_case("custom rule") do
    # uim-pref saves these when the composing rule type is "Custom".
    # They're changed after skk is loaded like uim-pref changes them
    # while uim is running.
    def scheme
      <<~SCHEME
        (custom-set-value! 'ja-rk-rule-type 'custom)
        (custom-set-value! 'ja-rk-rule-table-basic
                           (cons '("xyz" "" "きゅー") ja-rk-rule-table-basic))
      SCHEME
    end

    def test_input
      @driver.type("kyaxyz")
      assert_equal(["きゃ", "きゅー"], @driver.commits)
    end
  end

  # ~/.uim is loaded after skk when lazy loading is disabled.
  sub_test_case("~/.uim: ja-rk-rule-basic") do
    def scheme
      <<~SCHEME
        (set! ja-rk-rule-basic
              (cons '((("x" "y" "z")) ("きゅー" "キュー" "ｷｭｰ"))
                    ja-rk-rule-basic))
        (ja-rk-rule-update)
      SCHEME
    end

    def test_input
      @driver.type("kyaxyz")
      assert_equal(["きゃ", "きゅー"], @driver.commits)
    end
  end

  # ~/.uim for uim 1.9.9 or earlier may change skk-ja-rk-rule. It's
  # ignored.
  sub_test_case("~/.uim: skk-ja-rk-rule") do
    def scheme
      <<~SCHEME
        (define skk-ja-rk-rule
          (append '(((("x" "y" "z")) ("きゅー" "キュー" "ｷｭｰ")))
                  skk-ja-rk-rule))
      SCHEME
    end

    def test_input
      @driver.type("kyaxyz")
      assert_equal(["きゃ"], @driver.commits)
    end
  end

  sub_test_case("skk-kcode-input-key?: \\") do
    def scheme
      super + <<~'SCHEME'
        (define-key skk-kcode-input-key? "\\")
      SCHEME
    end

    def test_control_key_in_kcode_state
      @driver.type("\\30")
      @driver.press("C-a")
      @driver.type("21")
      assert_equal([[UNDERLINE, "JIS "], [UNDERLINE, "3021"]],
                   preedit)
    end
  end

  sub_test_case("C-i") do
    def test_only_pending_romaji
      commit_kana("kanji")
      @driver.press("K")
      @driver.press("C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かんじ"]],
                   preedit)
    end

    def test_only_pending_romaji_exact_match
      commit_kana("ka")
      @driver.type("K")
      @driver.press("C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "か"]],
                   preedit)
    end

    def test_recently_used
      commit_kana("kanji")
      commit_kana("ka")
      @driver.press("K")
      @driver.press("C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "か"]],
                   preedit)
    end

    def test_recently_used_next
      commit_kana("kanji")
      commit_kana("ka")
      @driver.press("K")
      @driver.press("C-i", "C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かんじ"]],
                   preedit)
    end

    def test_recently_registered
      commit_kana("kana")
      commit_kana("kanji")
      @driver.type("Kana")
      @driver.press("space", "space")
      @driver.type("Kanaq")
      @driver.press("return")
      @driver.type("Ka")
      @driver.press("C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かな"]],
                   preedit)
    end

    def test_kana_head_excludes_head
      commit_kana("kanji")
      commit_kana("ka")
      @driver.type("Ka")
      @driver.press("C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かんじ"]],
                   preedit)
    end

    def test_pending_k
      commit_kana("sankou")
      commit_kana("sanka")
      @driver.type("Sank")
      @driver.press("C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "さんか"]],
                   preedit)
    end

    def test_pending_k_next
      commit_kana("sankou")
      commit_kana("sanka")
      @driver.type("Sank")
      @driver.press("C-i", "C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "さんこう"]],
                   preedit)
    end

    def test_c_of_cha
      commit_kana("chawan")
      @driver.type("C")
      @driver.press("C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "ちゃわん"]],
                   preedit)
    end

    def test_no_candidate
      commit_kana("sankou")
      @driver.type("Sans")
      @driver.press("C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "さん"], [UNDERLINE, "s"]],
                   preedit)
    end

    def test_purged_word
      commit_kana("kanji")
      purge_kana("kanji")
      @driver.type("Ka")
      @driver.press("C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "か"]],
                   preedit)
    end

    def test_cancel_no_candidate
      commit_kana("sankou")
      @driver.type("Sans")
      @driver.press("C-i")
      @driver.press("C-g")
      assert_equal([], preedit)
    end

    sub_test_case("skk-use-numeric-conversion?: #t") do
      def scheme
        super + <<~SCHEME
          (set! skk-use-numeric-conversion? #t)
        SCHEME
      end

      def test_number_head
        commit_kana("1gatsu")
        @driver.press("S-q")
        @driver.type("1g")
        @driver.press("C-i")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "1がつ"]],
                     preedit)
      end

      def test_number_head_after_cancel
        commit_kana("1gatsu")
        @driver.press("S-q")
        @driver.type("1g")
        @driver.press("C-i", "C-g", "C-i")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "1がつ"]],
                     preedit)
      end
    end

    sub_test_case("skk-completion-use-pending-romaji?: #f") do
      def scheme
        super + <<~SCHEME
          (set! skk-completion-use-pending-romaji? #f)
        SCHEME
      end

      def test_only_pending_romaji
        commit_kana("sanka")
        commit_kana("sansei")
        @driver.type("S")
        @driver.press("C-i")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "s"]],
                     preedit)
      end

      def test_cancel_only_pending_romaji
        commit_kana("sanka")
        commit_kana("sansei")
        @driver.type("S")
        @driver.press("C-i")
        @driver.press("C-g")
        assert_equal([], preedit)
      end

      def test_kana_head
        commit_kana("sanka")
        commit_kana("sansei")
        @driver.type("Sa")
        @driver.press("C-i")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "さんせい"]],
                     preedit)
      end

      def test_pending_k
        commit_kana("sanka")
        commit_kana("sansei")
        @driver.type("Sank")
        @driver.press("C-i")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "さんせい"]],
                     preedit)
      end

      def test_pending_n
        commit_kana("kanji")
        commit_kana("kana")
        @driver.type("Kan")
        @driver.press("C-i")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かんじ"]],
                     preedit)
      end

      def test_cancel_pending_n
        commit_kana("kanji")
        commit_kana("kana")
        @driver.type("Kan")
        @driver.press("C-i")
        @driver.press("C-g")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "か"], [UNDERLINE, "n"]],
                     preedit)
      end

      def test_pending_n_no_candidate
        @driver.type("Kan")
        @driver.press("C-i")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "か"], [UNDERLINE, "n"]],
                     preedit)
      end

      def test_cancel_pending_n_no_candidate
        @driver.type("Kan")
        @driver.press("C-i")
        @driver.press("C-g")
        assert_equal([], preedit)
      end

      def test_pending_n_candidate_only_for_head
        commit_kana("kana")
        @driver.type("Kan")
        @driver.press("C-i")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "か"], [UNDERLINE, "n"]],
                     preedit)
      end
    end

    sub_test_case("skk-use-skkserv?: #t") do
      def scheme
        super + skkserv_scheme
      end

      sub_test_case("skk-skkserv-enable-completion?: #t") do
        def scheme
          super + <<~SCHEME
            (set! skk-skkserv-enable-completion? #t)
          SCHEME
        end

        def test_only_pending_romaji
          @driver.type("S")
          @driver.press("C-i")
          assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "さんか"]],
                       preedit)
        end
      end

      sub_test_case("skk-skkserv-enable-completion?: #f") do
        def scheme
          super + <<~SCHEME
            (set! skk-skkserv-enable-completion? #f)
          SCHEME
        end

        def test_pending_n
          @driver.type("Kan")
          @driver.press("C-i")
          assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "か"], [UNDERLINE, "n"]],
                       preedit)
        end
      end
    end
  end

  sub_test_case("C-A-i") do
    def test_restart_from_current_candidate
      commit_kana("sankan")
      commit_kana("sankou")
      commit_kana("sanka")
      @driver.type("Sank")
      @driver.press("C-i", "C-A-i", "C-i")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "さんかん"]],
                   preedit)
    end

    def test_cancel_no_candidate
      commit_kana("kanji")
      @driver.type("Ka")
      @driver.press("C-i", "C-A-i", "C-g")
      assert_equal([], preedit)
    end
  end

  sub_test_case("skk-dcomp-activate?: #t") do
    def scheme
      super + <<~SCHEME
        (set! skk-dcomp-activate? #t)
      SCHEME
    end

    sub_test_case("dynamic completion") do
      def test_only_pending_romaji
        commit_kana("kanji")
        @driver.press("K")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "k"],
                       [UNDERLINE, "かんじ"],
                     ],
                     preedit)
      end

      def test_only_pending_romaji_after_shift_q
        commit_kana("kanji")
        @driver.press("S-q")
        @driver.type("k")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "k"],
                       [UNDERLINE, "かんじ"],
                     ],
                     preedit)
      end

      def test_recently_used_in_another_row
        commit_kana("kanji")
        commit_kana("kisetsu")
        @driver.press("K")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "k"],
                       [UNDERLINE, "きせつ"],
                     ],
                     preedit)
      end

      def test_c_of_cha
        commit_kana("chawan")
        @driver.type("C")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "c"],
                       [UNDERLINE, "ちゃわん"],
                     ],
                     preedit)
      end

      def test_pending_k_exact_match
        commit_kana("sanka")
        @driver.type("Sank")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "さん"],
                       [UNDERLINE, "k"],
                       [UNDERLINE, "か"],
                     ],
                     preedit)
      end

      def test_purged_word
        commit_kana("kanji")
        purge_kana("kanji")
        @driver.press("K")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "k"]],
                     preedit)
      end

      def test_purged_word_with_learned_candidate
        commit_kana("kanji")
        # Learn the second candidate too.
        @driver.type("Kanji")
        @driver.press("space", "space", "return")
        purge_kana("kanji")
        @driver.press("K")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "k"],
                       [UNDERLINE, "かんじ"],
                     ],
                     preedit)
      end

      sub_test_case("skk-completion-use-pending-romaji?: #f") do
        def scheme
          super + <<~SCHEME
            (set! skk-completion-use-pending-romaji? #f)
          SCHEME
        end

        def test_only_pending_romaji
          commit_kana("kanji")
          @driver.type("K")
          assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "k"]],
                       preedit)
        end

        def test_kana_head
          commit_kana("kanji")
          @driver.type("Ka")
          assert_equal([
                         [UNDERLINE, "▽"],
                         [UNDERLINE, "か"],
                         [UNDERLINE, "んじ"],
                       ],
                       preedit)
        end

        def test_pending_n
          commit_kana("kanji")
          @driver.type("Kan")
          assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "か"], [UNDERLINE, "n"]],
                       preedit)
        end
      end
    end

    sub_test_case("C-i") do
      def test_cancel
        commit_kana("sanka")
        @driver.type("Sank")
        @driver.press("C-i")
        @driver.press("C-g")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "さん"],
                       [UNDERLINE, "k"],
                       [UNDERLINE, "か"],
                     ],
                     preedit)
      end

      def test_convert_then_cancel
        commit_kana("sankan")
        commit_kana("sanka")
        @driver.type("Sa")
        @driver.press("C-i", "space", "C-g")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "さんか"], [CURSOR, ""],
                      [UNDERLINE, "ん"]],
                     @driver.preedit)
      end
    end

    sub_test_case("C-A-i") do
      def test_cancel
        commit_kana("sanka")
        commit_kana("sankan")
        commit_kana("sankou")
        @driver.type("Sa")
        @driver.press("C-i", "C-i", "C-i", "C-A-i")
        @driver.press("C-g")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "さんか"],
                       [UNDERLINE, "ん"],
                     ],
                     preedit)
      end
    end

    sub_test_case("C-A-j") do
      def test_pending_k
        commit_kana("aka")
        commit_kana("ato")
        @driver.type("Ak")
        @driver.press("C-A-j")
        assert_equal([["赤", "後", "赤"], []],
                     [@driver.commits, preedit])
      end

      def test_pending_n
        commit_kana("anzen")
        @driver.type("An")
        @driver.press("C-A-j")
        assert_equal([["安全", "安全"], []], [@driver.commits, preedit])
      end

      def test_only_pending_romaji
        commit_kana("sanka")
        @driver.press("S")
        @driver.press("C-A-j")
        assert_equal([["参加", "参加"], []], [@driver.commits, preedit])
      end

      def test_no_candidate
        @driver.type("Un")
        @driver.press("C-A-j")
        assert_equal([["うん"], []], [@driver.commits, preedit])
      end
    end

    sub_test_case("A-space") do
      def test_pending_k
        commit_kana("aka")
        commit_kana("ato")
        @driver.type("Ak")
        @driver.press("A-space")
        assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "赤"]],
                     preedit)
      end

      def test_pending_n
        commit_kana("anzen")
        @driver.type("An")
        @driver.press("A-space")
        assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "安全"]],
                     preedit)
      end

      def test_only_pending_romaji
        commit_kana("sanka")
        @driver.press("S")
        @driver.press("A-space")
        assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "参加"]],
                     preedit)
      end
    end

    sub_test_case("skk-show-completion-conversion: 'preedit") do
      def scheme
        super + <<~SCHEME
          (set! skk-show-completion-conversion 'preedit)
        SCHEME
      end

      def test_shown
        commit_kana("kisetsu")
        @driver.type("Ki")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "き"],
                       [UNDERLINE, "せつ"],
                       [UNDERLINE, "=>季節"],
                     ],
                     preedit)
      end

      def test_commit
        commit_kana("kisetsu")
        @driver.type("Ki")
        @driver.press("C-A-j")
        assert_equal([["季節", "季節"], []],
                     [@driver.commits, preedit])
      end

      def test_only_pending_romaji
        commit_kana("kana")
        @driver.type("K")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "k"],
                       [UNDERLINE, "かな"],
                       [UNDERLINE, "=>仮名"],
                     ],
                     preedit)
      end

      def test_pending_n
        commit_kana("kana")
        @driver.type("Kan")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "か"],
                       [UNDERLINE, "n"],
                       [UNDERLINE, "な"],
                       [UNDERLINE, "=>仮名"],
                     ],
                     preedit)
      end

      def test_completion_shown
        commit_kana("sankann")
        commit_kana("sanka")
        @driver.type("S")
        @driver.press("C-i")
        @driver.press("C-i")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "さんかん"],
                       [UNDERLINE, "=>参観"],
                     ],
                     preedit)
      end

      def test_completion_commit
        commit_kana("sankann")
        commit_kana("sanka")
        @driver.type("S")
        @driver.press("C-i")
        @driver.press("C-i")
        @driver.press("C-A-j")
        assert_equal(["参観", []], [@driver.commits.last, preedit])
      end

      def test_no_candidate_window
        commit_kana("kisetsu")
        @driver.type("Ki")
        assert_nil(@driver.candidates)
      end

      def test_recursive_learning
        commit_kana("kisetsu")
        @driver.type("Mitouroku")
        @driver.press("space")
        @driver.type("Ki")
        assert_equal([
                       [UNDERLINE, "▼"],
                       [UNDERLINE, "みとうろく"],
                       [UNDERLINE, "【"],
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "き"],
                       [UNDERLINE, "せつ"],
                       [UNDERLINE, "=>季節"],
                       [UNDERLINE, "】"],
                     ],
                     preedit)
      end

      def test_commit_in_recursive_learning
        commit_kana("kisetsu")
        @driver.type("Mitouroku")
        @driver.press("space")
        @driver.type("Ki")
        @driver.press("C-A-j")
        assert_equal([
                       [UNDERLINE, "▼"],
                       [UNDERLINE, "みとうろく"],
                       [UNDERLINE, "【"],
                       [UNDERLINE, "季節"],
                       [UNDERLINE, "】"],
                     ],
                     preedit)
      end

      def test_backspace_to_completion
        commit_kana("kisetsu")
        @driver.type("Kika")
        @driver.press("C-h")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "き"],
                       [UNDERLINE, "せつ"],
                       [UNDERLINE, "=>季節"],
                     ],
                     preedit)
      end

      def test_backspace_to_empty
        commit_kana("kisetsu")
        @driver.type("Ki")
        @driver.press("C-h")
        assert_equal([[UNDERLINE, "▽"]], preedit)
      end

      def test_typed_completely
        commit_kana("kisetsu")
        @driver.type("Kisetu")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "きせつ"],
                       [UNDERLINE, "=>季節"],
                     ],
                     preedit)
      end

      def test_conversion
        commit_kana("kana")
        @driver.type("Ka")
        @driver.press("space")
        assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "蚊"]],
                     preedit)
      end

      def test_cancel_okuri_ari_conversion
        commit_kana("Kanji")
        @driver.type("KanJi")
        @driver.press("return")
        @driver.type("KanJi")
        @driver.press("C-g")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "かんじ"], [UNDERLINE, "=>漢字"]],
                     preedit)
      end

      sub_test_case("skk-preedit-attr-dcomp-conversion: preedit-reverse") do
        def scheme
          super + <<~SCHEME
            (set! skk-style-ddskk-like
                  (append skk-style-ddskk-like
                          '((skk-preedit-attr-dcomp-conversion . preedit-reverse))))
          SCHEME
        end

        def test_shown
          commit_kana("kisetsu")
          @driver.type("Ki")
          assert_equal([
                         [UNDERLINE, "▽"],
                         [UNDERLINE, "き"],
                         [UNDERLINE, "せつ"],
                         [REVERSE, "=>季節"],
                       ],
                       preedit)
        end
      end

      sub_test_case("style without skk-preedit-attr-dcomp-conversion") do
        def scheme
          super + <<~SCHEME
            (set! skk-style-ddskk-like
                  (filter (lambda (entry)
                            (not (eq? (car entry)
                                      'skk-preedit-attr-dcomp-conversion)))
                          skk-style-ddskk-like))
          SCHEME
        end

        def test_shown
          commit_kana("kisetsu")
          @driver.type("Ki")
          assert_equal([
                         [UNDERLINE, "▽"],
                         [UNDERLINE, "き"],
                         [UNDERLINE, "せつ"],
                         [UNDERLINE, "=>季節"],
                       ],
                       preedit)
        end

        sub_test_case("skk-dcomp-include-exact-match?: #f") do
          def test_exact_match
            commit_kana("sankann")
            commit_kana("sanka")
            @driver.type("Sanka")
            assert_equal([
                           [UNDERLINE, "▽"],
                           [UNDERLINE, "さんか"],
                           [UNDERLINE, "ん"],
                           [UNDERLINE, "=>参観"],
                         ],
                         preedit)
          end

          def test_fallback
            commit_kana("sanka")
            @driver.type("Sanka")
            assert_equal([
                           [UNDERLINE, "▽"],
                           [UNDERLINE, "さんか"],
                           [UNDERLINE, "=>参加"],
                         ],
                         preedit)
          end

          def test_no_fallback_with_pending_kana
            commit_kana("sanka")
            @driver.type("Sankan")
            assert_equal([
                           [UNDERLINE, "▽"],
                           [UNDERLINE, "さんか"],
                           [UNDERLINE, "n"],
                         ],
                         preedit)
          end
        end

        sub_test_case("skk-dcomp-include-exact-match?: #t") do
          def scheme
            super + <<~SCHEME
              (set! skk-dcomp-include-exact-match? #t)
            SCHEME
          end

          def test_exact_match
            commit_kana("sankann")
            commit_kana("sanka")
            @driver.type("Sanka")
            assert_equal([
                           [UNDERLINE, "▽"],
                           [UNDERLINE, "さんか"],
                           [UNDERLINE, "=>参加"],
                         ],
                         preedit)
          end

          def test_next
            commit_kana("sankann")
            commit_kana("sanka")
            @driver.type("Sanka")
            @driver.press("C-i")
            assert_equal([
                           [UNDERLINE, "▽"],
                           [UNDERLINE, "さんかん"],
                           [UNDERLINE, "=>参観"],
                         ],
                         preedit)
          end

          def test_cancel_after_new_completion
            commit_kana("sankann")
            commit_kana("sanka")
            @driver.type("Sa")
            @driver.press("C-i", "C-A-i", "C-g")
            assert_equal([
                           [UNDERLINE, "▽"],
                           [UNDERLINE, "さんか"],
                           [UNDERLINE, "=>参加"],
                         ],
                         preedit)
          end

          def test_conversion
            commit_kana("sankann")
            commit_kana("sanka")
            @driver.type("Sanka")
            @driver.press("A-space")
            assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "参加"]],
                         preedit)
          end

          def test_commit
            commit_kana("sankann")
            commit_kana("sanka")
            @driver.type("Sanka")
            @driver.press("C-A-j")
            assert_equal([["参観", "参加", "参加"], []],
                         [@driver.commits, preedit])
          end
        end
      end
    end

    sub_test_case("skk-show-completion-conversion: 'candidate-window") do
      def scheme
        super + <<~SCHEME
          (set! skk-show-completion-conversion 'candidate-window)
        SCHEME
      end

      def test_shown
        commit_kana("kisetsu")
        @driver.type("Ki")
        assert_equal(["季節"], @driver.candidates)
      end

      def test_not_in_preedit
        commit_kana("kisetsu")
        @driver.type("Ki")
        assert_equal([
                       [UNDERLINE, "▽"],
                       [UNDERLINE, "き"],
                       [UNDERLINE, "せつ"],
                     ],
                     preedit)
      end

      def test_completion_shown
        commit_kana("sankann")
        commit_kana("sanka")
        @driver.type("S")
        @driver.press("C-i")
        @driver.press("C-i")
        assert_equal(["参観"], @driver.candidates)
      end

      def test_completion_commit
        commit_kana("sankann")
        commit_kana("sanka")
        @driver.type("S")
        @driver.press("C-i")
        @driver.press("C-i")
        @driver.press("C-A-j")
        assert_equal(["参観", nil], [@driver.commits.last, @driver.candidates])
      end

      def test_replace
        commit_kana("kisetsu")
        commit_kana("kana")
        @driver.type("K")
        @driver.type("i")
        assert_equal(["季節"], @driver.candidates)
      end

      def test_commit
        commit_kana("kisetsu")
        @driver.type("Ki")
        @driver.press("C-A-j")
        assert_equal([["季節", "季節"], nil],
                     [@driver.commits, @driver.candidates])
      end

      def test_cancel
        commit_kana("kisetsu")
        @driver.type("Ki")
        @driver.press("C-g")
        assert_equal([[], nil], [preedit, @driver.candidates])
      end

      def test_cancel_okuri_ari_conversion
        commit_kana("Kanji")
        @driver.type("KanJi")
        @driver.press("return")
        @driver.type("KanJi")
        @driver.press("C-g")
        assert_equal([["漢字"], [[UNDERLINE, "▽"], [UNDERLINE, "かんじ"]]],
                     [@driver.candidates, preedit])
      end

      def test_typed_completely
        commit_kana("kisetsu")
        @driver.type("Kisetu")
        assert_equal(["季節"], @driver.candidates)
      end

      def test_conversion
        commit_kana("kana")
        @driver.type("Ka")
        @driver.press("space")
        assert_nil(@driver.candidates)
      end

      def test_conversion_without_candidate
        commit_kana("chawan")
        @driver.type("Chawa")
        @driver.press("space")
        assert_nil(@driver.candidates)
      end

      def test_cancel_recursive_learning
        commit_kana("chawan")
        @driver.type("Chawa")
        @driver.press("space")
        @driver.press("C-g")
        assert_equal(["茶碗"], @driver.candidates)
      end

      def test_cancel_completion_in_recursive_learning
        commit_kana("kisetsu")
        @driver.type("Mitouroku")
        @driver.press("space")
        @driver.type("Ki")
        @driver.press("C-g")
        assert_nil(@driver.candidates)
      end

      sub_test_case("skk-candidate-op-count: 1") do
        def scheme
          super + <<~SCHEME
            (set! skk-candidate-op-count 1)
          SCHEME
        end

        def test_conversion
          commit_kana("kana")
          @driver.type("Ka")
          @driver.press("space")
          assert_equal(["蚊"], @driver.candidates)
        end

        def test_conversion_in_recursive_learning
          commit_kana("kana")
          @driver.type("Mitouroku")
          @driver.press("space")
          @driver.type("Ka")
          @driver.press("space")
          assert_equal(["蚊"], @driver.candidates)
        end
      end
    end
  end

  sub_test_case("skk-show-completion-conversion: 'preedit") do
    def scheme
      super + <<~SCHEME
        (set! skk-show-completion-conversion 'preedit)
      SCHEME
    end

    def test_dcomp_inactive
      commit_kana("kisetsu")
      @driver.type("Ki")
      assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "き"]], preedit)
    end

    def test_completion_conversion
      commit_kana("kisetsu")
      @driver.type("Ki")
      @driver.press("C-i")
      assert_equal([
                     [UNDERLINE, "▽"],
                     [UNDERLINE, "きせつ"],
                     [UNDERLINE, "=>季節"],
                   ],
                   preedit)
    end

    sub_test_case("with cursor on preedit") do
      def scheme
        super + <<~SCHEME
          (set! skk-show-cursor-on-preedit? #t)
        SCHEME
      end

      def test_cursor_is_before_conversion
        commit_kana("kisetsu")
        @driver.type("Ki")
        @driver.press("C-i")
        assert_equal([[UNDERLINE, "▽"], [UNDERLINE, "きせつ"], [CURSOR, ""],
                      [UNDERLINE, "=>季節"]],
                     @driver.preedit)
      end
    end
  end

  sub_test_case("skk-show-completion-conversion: 'candidate-window") do
    def scheme
      super + <<~SCHEME
        (set! skk-show-completion-conversion 'candidate-window)
      SCHEME
    end

    def test_completion_conversion
      commit_kana("kisetsu")
      @driver.type("Ki")
      @driver.press("C-i")
      assert_equal(["季節"], @driver.candidates)
    end
  end

  sub_test_case("skk-show-dcomp-conversion (deprecated): 'preedit") do
    def scheme
      super + <<~SCHEME
        (set! skk-show-dcomp-conversion 'preedit)
      SCHEME
    end

    def test_completion_conversion
      commit_kana("kisetsu")
      @driver.type("Ki")
      @driver.press("C-i")
      assert_equal([
                     [UNDERLINE, "▽"],
                     [UNDERLINE, "きせつ"],
                     [UNDERLINE, "=>季節"],
                   ],
                   preedit)
    end
  end

  sub_test_case("skk-show-dcomp-conversion (deprecated): 'candidate-window") do
    def scheme
      super + <<~SCHEME
        (set! skk-show-dcomp-conversion 'candidate-window)
      SCHEME
    end

    def test_completion_conversion
      commit_kana("kisetsu")
      @driver.type("Ki")
      @driver.press("C-i")
      assert_equal([
                     [UNDERLINE, "▽"],
                     [UNDERLINE, "きせつ"],
                   ],
                   preedit)
      assert_equal(["季節"], @driver.candidates)
    end
  end

  sub_test_case("skk-show-completion-conversion and skk-show-dcomp-conversion") do
    def scheme
      super + <<~SCHEME
        (set! skk-show-completion-conversion 'candidate-window)
        (set! skk-show-dcomp-conversion 'preedit)
      SCHEME
    end

    def test_completion_conversion
      commit_kana("kisetsu")
      @driver.type("Ki")
      @driver.press("C-i")
      assert_equal([
                     [UNDERLINE, "▽"],
                     [UNDERLINE, "きせつ"],
                   ],
                   preedit)
      assert_equal(["季節"], @driver.candidates)
    end
  end

  sub_test_case("skk-use-candidate-window?: #f") do
    def scheme
      super + <<~SCHEME
        (set! skk-use-candidate-window? #f)
        (set! skk-candidate-op-count 1)
        (set! skk-nr-candidate-max 1)
      SCHEME
    end

    def test_next_candidate
      @driver.type("Kanji")
      @driver.press("space", "space")
      assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "幹事"]],
                   preedit)
    end

    def test_previous_candidate
      @driver.type("Kanji")
      @driver.press("space", "space", "x")
      assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "漢字"]],
                   preedit)
    end

    def test_register_after_last_candidate
      @driver.type("Kanji")
      @driver.press("space", "space", "space")
      assert_equal([[UNDERLINE, "▼"], [UNDERLINE, "かんじ"],
                    [UNDERLINE, "【"], [UNDERLINE, "】"]],
                   preedit)
    end
  end

  sub_test_case("skk-use-numeric-conversion?: #t") do
    def scheme
      super + <<~SCHEME
        (set! skk-use-numeric-conversion? #t)
      SCHEME
    end

    def test_okuri_ari
      @driver.press("S-q")
      @driver.type("5nenbuRi")
      assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "５年振"], [UNDERLINE, "り"]],
                   preedit)
    end

    def test_no_candidate
      @driver.type("/p999")
      @driver.press("space")
      assert_equal([[UNDERLINE, "▼"], [UNDERLINE, "p#"],
                    [UNDERLINE, "【"], [UNDERLINE, "】"]],
                   preedit)
    end

    def test_mixed_methods
      @driver.type("/125-3")
      @driver.press("space")
      assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "東京都葛飾区３番地"]],
                   preedit)
    end

    def test_second_candidate
      @driver.type("/p125")
      @driver.press("space", "space")
      assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "東京都葛飾区役所"]],
                   preedit)
    end

    def test_two_numbers
      @driver.type("/125-3")
      @driver.press("space", "space")
      assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "東京都葛飾区３丁目"]],
                   preedit)
    end

    def test_registered_okuri_ari_after_restart
      @driver.press("S-q")
      @driver.type("2kaidaTe")
      @driver.type("l#1")
      @driver.press("C-j")
      @driver.type("Kaidate")
      @driver.press("space", "return", "return")
      @driver.stop
      @driver.start
      @driver.press("S-space", "S-q")
      @driver.type("3kaidaTe")
      assert_equal([[UNDERLINE, "▼"], [REVERSE | CURSOR, "３階建"], [UNDERLINE, "て"]],
                   preedit)
    end

    sub_test_case("skk-candidate-op-count: 1") do
      def scheme
        super + <<~SCHEME
          (set! skk-candidate-op-count 1)
        SCHEME
      end

      def test_candidates
        @driver.type("/p130")
        @driver.press("space")
        assert_equal(["東京都墨田区", "墨田区", "東京都墨田区役所", "墨田区役所"],
                     @driver.candidates)
      end
    end
  end

  private
  # skkserv replaces the local dictionary, so the candidates come from
  # FakeSKKServer.
  def skkserv_scheme
    <<~SCHEME
      (set! skk-use-skkserv? #t)
      (set! skk-skkserv-use-env? #f)
      (set! skk-skkserv-hostname "127.0.0.1")
      (set! skk-skkserv-portnum #{@server.port})
    SCHEME
  end

  # Completion only uses words already looked up in the dictionary.
  def commit_kana(text)
    @driver.press("S-q")
    @driver.type(text)
    @driver.press("space", "return")
  end

  # Purge the first candidate of the word from the personal dictionary.
  def purge_kana(text)
    @driver.press("S-q")
    @driver.type(text)
    @driver.press("space", "S-x")
    @driver.type("yes")
    @driver.press("return")
  end

  # skk shows empty segments too, for example for the cursor and the
  # okurigana. They're ignored.
  def preedit
    @driver.preedit.reject {|_attribute, text| text.empty?}
  end
end
