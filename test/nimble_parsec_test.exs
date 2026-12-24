defmodule NimbleParsecTest.QuotedTraversal do
  def error(_rest, _acc, _context, _line, _offset), do: {:error, "quoted traversal error"}
end

defmodule NimbleParsecTest do
  use ExUnit.Case, async: true

  import NimbleParsec
  import ExUnit.CaptureIO

  describe "ascii_char/2 combinator without newlines" do
    defparsecp :only_ascii, ascii_char([?0..?9]) |> ascii_char([])
    defparsecp :multi_ascii, ascii_char([?0..?9, ?z..?a//-1])
    defparsecp :multi_ascii_with_not, ascii_char([?0..?9, ?z..?a//-1, not: ?c])
    defparsecp :multi_ascii_with_multi_not, ascii_char([?0..?9, ?z..?a//-1, not: ?c, not: ?d..?e])
    defparsecp :ascii_newline, ascii_char([?0..?9, ?\n]) |> ascii_char([?a..?z, ?\n])
    defparsecp :ascii_only_newline, ascii_char([?\n])
    defparsecp :none_ascii, ascii_char([?\a..?\n])

    @error "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character"

    test "returns ok/error on composition" do
      assert only_ascii("1a") == {:ok, [?1, ?a], "", %{}, {1, 0}, 2}
      assert only_ascii("11") == {:ok, [?1, ?1], "", %{}, {1, 0}, 2}
      assert only_ascii("a1") == {:error, @error, "a1", %{}, {1, 0}, 0}
    end

    @error "expected ASCII character in the range \"0\" to \"9\" or in the range \"z\" to \"a\""

    test "returns ok/error on multiple ranges" do
      assert multi_ascii("1a") == {:ok, [?1], "a", %{}, {1, 0}, 1}
      assert multi_ascii("a1") == {:ok, [?a], "1", %{}, {1, 0}, 1}
      assert multi_ascii("++") == {:error, @error, "++", %{}, {1, 0}, 0}
    end

    @error "expected ASCII character in the range \"0\" to \"9\" or in the range \"z\" to \"a\", and not equal to \"c\""

    test "returns ok/error on multiple ranges with not" do
      assert multi_ascii_with_not("1a") == {:ok, [?1], "a", %{}, {1, 0}, 1}
      assert multi_ascii_with_not("a1") == {:ok, [?a], "1", %{}, {1, 0}, 1}
      assert multi_ascii_with_not("++") == {:error, @error, "++", %{}, {1, 0}, 0}
      assert multi_ascii_with_not("cc") == {:error, @error, "cc", %{}, {1, 0}, 0}
    end

    @error "expected ASCII character in the range \"0\" to \"9\" or in the range \"z\" to \"a\", and not equal to \"c\", and not in the range \"d\" to \"e\""

    test "returns ok/error on multiple ranges with multiple not" do
      assert multi_ascii_with_multi_not("1a") == {:ok, [?1], "a", %{}, {1, 0}, 1}
      assert multi_ascii_with_multi_not("a1") == {:ok, [?a], "1", %{}, {1, 0}, 1}
      assert multi_ascii_with_multi_not("++") == {:error, @error, "++", %{}, {1, 0}, 0}
      assert multi_ascii_with_multi_not("cc") == {:error, @error, "cc", %{}, {1, 0}, 0}
      assert multi_ascii_with_multi_not("de") == {:error, @error, "de", %{}, {1, 0}, 0}
    end

    @error "expected ASCII character in the range \"0\" to \"9\" or equal to \"\\n\", followed by ASCII character in the range \"a\" to \"z\" or equal to \"\\n\""

    test "returns ok/error even with newlines" do
      assert ascii_newline("1a\n") == {:ok, [?1, ?a], "\n", %{}, {1, 0}, 2}
      assert ascii_newline("1\na") == {:ok, [?1, ?\n], "a", %{}, {2, 2}, 2}
      assert ascii_newline("\nao") == {:ok, [?\n, ?a], "o", %{}, {2, 1}, 2}
      assert ascii_newline("x") == {:error, @error, "x", %{}, {1, 0}, 0}
    end

    @error "expected ASCII character equal to \"\\n\""

    test "returns ok/error on only newline" do
      assert ascii_only_newline("\n") == {:ok, ~c"\n", "", %{}, {2, 1}, 1}
      assert ascii_only_newline("x") == {:error, @error, "x", %{}, {1, 0}, 0}
    end

    @error "expected ASCII character in the range \"\\a\" to \"\\n\""

    test "returns ok/error on none ascii range" do
      assert none_ascii("\a\t\n") == {:ok, ~c"\a", "\t\n", %{}, {1, 0}, 1}
      assert none_ascii("x") == {:error, @error, "x", %{}, {1, 0}, 0}
    end

    test "is bound" do
      assert bound?(ascii_char([?0..?9]))
      assert bound?(ascii_char(not: ?\n))
    end
  end

  describe "utf8_char/2 combinator without newlines" do
    defparsecp :only_utf8, utf8_char([?0..?9]) |> utf8_char([])
    defparsecp :utf8_newline, utf8_char([]) |> utf8_char([?a..?z, ?\n])

    @error "expected utf8 codepoint in the range \"0\" to \"9\", followed by utf8 codepoint"

    test "returns ok/error on composition" do
      assert only_utf8("1a") == {:ok, [?1, ?a], "", %{}, {1, 0}, 2}
      assert only_utf8("11") == {:ok, [?1, ?1], "", %{}, {1, 0}, 2}
      assert only_utf8("1é") == {:ok, [?1, ?é], "", %{}, {1, 0}, 3}
      assert only_utf8("a1") == {:error, @error, "a1", %{}, {1, 0}, 0}
    end

    test "returns ok/error even with newlines" do
      assert utf8_newline("1a\n") == {:ok, [?1, ?a], "\n", %{}, {1, 0}, 2}
      assert utf8_newline("1\na") == {:ok, [?1, ?\n], "a", %{}, {2, 2}, 2}
      assert utf8_newline("éa\n") == {:ok, [?é, ?a], "\n", %{}, {1, 0}, 3}
      assert utf8_newline("é\na") == {:ok, [?é, ?\n], "a", %{}, {2, 3}, 3}
      assert utf8_newline("\nao") == {:ok, [?\n, ?a], "o", %{}, {2, 1}, 2}
    end

    test "is bound" do
      assert bound?(utf8_char([?0..?9]))
      assert bound?(utf8_char(not: ?\n))
    end
  end

  describe "integer/2 combinator with exact length" do
    defparsecp :exact_integer, integer(2)
    defparsecp :prefixed_integer, string("T") |> integer(2)

    @error "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

    test "returns ok/error" do
      assert exact_integer("12") == {:ok, [12], "", %{}, {1, 0}, 2}
      assert exact_integer("123") == {:ok, [12], "3", %{}, {1, 0}, 2}
      assert exact_integer("1a3") == {:error, @error, "1a3", %{}, {1, 0}, 0}
    end

    @error "expected string \"T\", followed by ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

    test "returns ok/error with previous document" do
      assert prefixed_integer("T12") == {:ok, ["T", 12], "", %{}, {1, 0}, 3}
      assert prefixed_integer("T123") == {:ok, ["T", 12], "3", %{}, {1, 0}, 3}
      assert prefixed_integer("T1a3") == {:error, @error, "T1a3", %{}, {1, 0}, 0}
    end

    test "is bound" do
      assert bound?(integer(2))
      assert bound?(string("T") |> integer(2))
      assert bound?(string("T") |> integer(2) |> string("E"))
    end
  end

  describe "integer/2 combinator with min/max" do
    defparsecp :min_integer, integer(min: 2)
    defparsecp :max_integer, integer(max: 3)
    defparsecp :min_max_integer, integer(min: 2, max: 3)

    @error "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

    @error_min_length "expected ASCII character in the range \"0\" to \"9\""

    test "returns ok/error with min" do
      assert min_integer("12") == {:ok, [12], "", %{}, {1, 0}, 2}
      assert min_integer("123") == {:ok, [123], "", %{}, {1, 0}, 3}
      assert min_integer("123o") == {:ok, [123], "o", %{}, {1, 0}, 3}
      assert min_integer("1234") == {:ok, [1234], "", %{}, {1, 0}, 4}
      assert min_integer("1") == {:error, @error, "1", %{}, {1, 0}, 0}
      assert min_integer("") == {:error, @error, "", %{}, {1, 0}, 0}
    end

    test "returns ok/error with max" do
      assert max_integer("") == {:error, @error_min_length, "", %{}, {1, 0}, 0}
      assert max_integer("1") == {:ok, [1], "", %{}, {1, 0}, 1}
      assert max_integer("12") == {:ok, [12], "", %{}, {1, 0}, 2}
      assert max_integer("123") == {:ok, [123], "", %{}, {1, 0}, 3}
      assert max_integer("1234") == {:ok, [123], "4", %{}, {1, 0}, 3}
      assert max_integer("123o") == {:ok, [123], "o", %{}, {1, 0}, 3}
    end

    test "returns ok/error with min/max" do
      assert min_max_integer("1") == {:error, @error, "1", %{}, {1, 0}, 0}
      assert min_max_integer("12") == {:ok, [12], "", %{}, {1, 0}, 2}
      assert min_max_integer("123") == {:ok, [123], "", %{}, {1, 0}, 3}
      assert min_max_integer("1234") == {:ok, [123], "4", %{}, {1, 0}, 3}
      assert min_max_integer("123o") == {:ok, [123], "o", %{}, {1, 0}, 3}
    end

    test "is not bound" do
      assert not_bound?(integer(min: 3))
      assert not_bound?(integer(max: 3))
      assert not_bound?(integer(min: 1, max: 3))
    end
  end

  describe "string/2 combinator" do
    defparsecp :only_string, string("TO")
    defparsecp :only_string_with_newline, string("T\nO")

    test "returns ok/error" do
      assert only_string("TO") == {:ok, ["TO"], "", %{}, {1, 0}, 2}
      assert only_string("TOC") == {:ok, ["TO"], "C", %{}, {1, 0}, 2}
      assert only_string("AO") == {:error, "expected string \"TO\"", "AO", %{}, {1, 0}, 0}
    end

    test "properly counts newlines" do
      assert only_string_with_newline("T\nO") == {:ok, ["T\nO"], "", %{}, {2, 2}, 3}
      assert only_string_with_newline("T\nOC") == {:ok, ["T\nO"], "C", %{}, {2, 2}, 3}

      assert only_string_with_newline("A\nO") ==
               {:error, "expected string \"T\\nO\"", "A\nO", %{}, {1, 0}, 0}
    end

    test "is bound" do
      assert bound?(string("T"))
    end
  end

  describe "ascii_string/2 combinator with exact length" do
    defparsecp :exact_ascii_string, ascii_string([?a..?z], 2)

    @error "expected ASCII character in the range \"a\" to \"z\", followed by ASCII character in the range \"a\" to \"z\""

    test "returns ok/error" do
      assert exact_ascii_string("ab") == {:ok, ["ab"], "", %{}, {1, 0}, 2}
      assert exact_ascii_string("abc") == {:ok, ["ab"], "c", %{}, {1, 0}, 2}
      assert exact_ascii_string("1ab") == {:error, @error, "1ab", %{}, {1, 0}, 0}
    end

    test "is bound" do
      assert bound?(ascii_string([?a..?z], 2))
    end
  end

  describe "ascii_string/2 combinator with min/max" do
    defparsecp :min_ascii_string, ascii_string([?0..?9], min: 2)
    defparsecp :max_ascii_string, ascii_string([?0..?9], max: 3)
    defparsecp :min_max_ascii_string, ascii_string([?0..?9], min: 2, max: 3)
    defparsecp :min_zero_ascii_string, ascii_string([?0..?9], min: 0)

    @error "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

    test "returns ok/error with min" do
      assert min_ascii_string("12") == {:ok, ["12"], "", %{}, {1, 0}, 2}
      assert min_ascii_string("123") == {:ok, ["123"], "", %{}, {1, 0}, 3}
      assert min_ascii_string("123o") == {:ok, ["123"], "o", %{}, {1, 0}, 3}
      assert min_ascii_string("1234") == {:ok, ["1234"], "", %{}, {1, 0}, 4}
      assert min_ascii_string("1") == {:error, @error, "1", %{}, {1, 0}, 0}

      assert min_zero_ascii_string("12") == {:ok, ["12"], "", %{}, {1, 0}, 2}
      assert min_zero_ascii_string("123o") == {:ok, ["123"], "o", %{}, {1, 0}, 3}
      assert min_zero_ascii_string("o") == {:ok, [""], "o", %{}, {1, 0}, 0}
      assert min_zero_ascii_string("") == {:ok, [""], "", %{}, {1, 0}, 0}
    end

    test "returns ok/error with max" do
      assert max_ascii_string("1") == {:ok, ["1"], "", %{}, {1, 0}, 1}
      assert max_ascii_string("12") == {:ok, ["12"], "", %{}, {1, 0}, 2}
      assert max_ascii_string("123") == {:ok, ["123"], "", %{}, {1, 0}, 3}
      assert max_ascii_string("1234") == {:ok, ["123"], "4", %{}, {1, 0}, 3}
      assert max_ascii_string("123o") == {:ok, ["123"], "o", %{}, {1, 0}, 3}
    end

    test "returns ok/error with min/max" do
      assert min_max_ascii_string("1") == {:error, @error, "1", %{}, {1, 0}, 0}
      assert min_max_ascii_string("12") == {:ok, ["12"], "", %{}, {1, 0}, 2}
      assert min_max_ascii_string("123") == {:ok, ["123"], "", %{}, {1, 0}, 3}
      assert min_max_ascii_string("1234") == {:ok, ["123"], "4", %{}, {1, 0}, 3}
      assert min_max_ascii_string("12o") == {:ok, ["12"], "o", %{}, {1, 0}, 2}
    end

    test "treats a max without a min as min: 0" do
      assert ascii_string([?0..?9], max: 3) == ascii_string([?0..?9], min: 0, max: 3)
    end

    test "is not bound" do
      assert not_bound?(ascii_string([?0..?9], min: 3))
      assert not_bound?(ascii_string([?0..?9], max: 3))
      assert not_bound?(ascii_string([?0..?9], min: 1, max: 3))
    end
  end

  describe "utf8_string/2 combinator with exact length" do
    defparsecp :exact_utf8_string, utf8_string([], 2)
    defparsecp :zero_utf8_string, utf8_string([], 0)

    @error "expected utf8 codepoint, followed by utf8 codepoint"

    test "returns ok/error" do
      assert exact_utf8_string("áé") == {:ok, ["áé"], "", %{}, {1, 0}, 4}
      assert exact_utf8_string("áé\xFF") == {:ok, ["áé"], "\xFF", %{}, {1, 0}, 4}
      assert exact_utf8_string("\xFFáé") == {:error, @error, "\xFFáé", %{}, {1, 0}, 0}

      assert zero_utf8_string("áé") == {:ok, [""], "áé", %{}, {1, 0}, 0}
      assert zero_utf8_string("") == {:ok, [""], "", %{}, {1, 0}, 0}
    end

    test "is bound" do
      assert bound?(utf8_string([], 2))
    end
  end

  describe "utf8_string/2 combinator with min/max" do
    defparsecp :min_utf8_string, utf8_string([], min: 2)
    defparsecp :max_utf8_string, utf8_string([], max: 3)
    defparsecp :min_max_utf8_string, utf8_string([], min: 2, max: 3)
    defparsecp :min_zero_utf8_string, utf8_string([], min: 0)

    @error "expected utf8 codepoint, followed by utf8 codepoint"

    test "returns ok/error with min" do
      assert min_utf8_string("áé") == {:ok, ["áé"], "", %{}, {1, 0}, 4}
      assert min_utf8_string("áéí") == {:ok, ["áéí"], "", %{}, {1, 0}, 6}
      assert min_utf8_string("áéí\xFF") == {:ok, ["áéí"], "\xFF", %{}, {1, 0}, 6}
      assert min_utf8_string("áéíó") == {:ok, ["áéíó"], "", %{}, {1, 0}, 8}
      assert min_utf8_string("\xFF") == {:error, @error, "\xFF", %{}, {1, 0}, 0}

      assert min_zero_utf8_string("áé") == {:ok, ["áé"], "", %{}, {1, 0}, 4}
      assert min_zero_utf8_string("\xFF") == {:ok, [""], "\xFF", %{}, {1, 0}, 0}
    end

    test "returns ok/error with max" do
      assert max_utf8_string("á") == {:ok, ["á"], "", %{}, {1, 0}, 2}
      assert max_utf8_string("áé") == {:ok, ["áé"], "", %{}, {1, 0}, 4}
      assert max_utf8_string("áéí") == {:ok, ["áéí"], "", %{}, {1, 0}, 6}
      assert max_utf8_string("áéíó") == {:ok, ["áéí"], "ó", %{}, {1, 0}, 6}
      assert max_utf8_string("áéí\xFF") == {:ok, ["áéí"], "\xFF", %{}, {1, 0}, 6}
    end

    test "returns ok/error with min/max" do
      assert min_max_utf8_string("á") == {:error, @error, "á", %{}, {1, 0}, 0}
      assert min_max_utf8_string("áé") == {:ok, ["áé"], "", %{}, {1, 0}, 4}
      assert min_max_utf8_string("áéí") == {:ok, ["áéí"], "", %{}, {1, 0}, 6}
      assert min_max_utf8_string("áéíó") == {:ok, ["áéí"], "ó", %{}, {1, 0}, 6}
      assert min_max_utf8_string("áé\xFF") == {:ok, ["áé"], "\xFF", %{}, {1, 0}, 4}
    end

    test "treats a max without a min as min: 0" do
      assert utf8_string([], max: 3) == utf8_string([], min: 0, max: 3)
    end

    test "is not bound" do
      assert not_bound?(utf8_string([], min: 3))
      assert not_bound?(utf8_string([], max: 3))
      assert not_bound?(utf8_string([], min: 1, max: 3))
    end
  end

  describe "utf8_string/2 combinator with min/max over a newline-free range" do
    defparsecp :min_sliced_utf8_string, utf8_string([?a..?z, ?á..?é], min: 2)
    defparsecp :max_sliced_utf8_string, utf8_string([?a..?z, ?á..?é], max: 3)
    defparsecp :min_max_sliced_utf8_string, utf8_string([?a..?z, ?á..?é], min: 2, max: 3)
    defparsecp :min_zero_sliced_utf8_string, utf8_string([?a..?z, ?á..?é], min: 0)
    defparsecp :not_newline_utf8_string, utf8_string([not: ?\n], min: 1)

    @error "expected utf8 codepoint in the range \"a\" to \"z\" or in the range \"á\" to \"é\", " <>
             "followed by utf8 codepoint in the range \"a\" to \"z\" or in the range \"á\" to \"é\""

    test "returns ok/error with min" do
      assert min_sliced_utf8_string("áé") == {:ok, ["áé"], "", %{}, {1, 0}, 4}
      assert min_sliced_utf8_string("aébc") == {:ok, ["aébc"], "", %{}, {1, 0}, 5}
      assert min_sliced_utf8_string("áé1") == {:ok, ["áé"], "1", %{}, {1, 0}, 4}
      assert min_sliced_utf8_string("á") == {:error, @error, "á", %{}, {1, 0}, 0}
      assert min_sliced_utf8_string("1á") == {:error, @error, "1á", %{}, {1, 0}, 0}

      assert min_zero_sliced_utf8_string("áé") == {:ok, ["áé"], "", %{}, {1, 0}, 4}
      assert min_zero_sliced_utf8_string("aébc") == {:ok, ["aébc"], "", %{}, {1, 0}, 5}
      assert min_zero_sliced_utf8_string("1á") == {:ok, [""], "1á", %{}, {1, 0}, 0}
      assert min_zero_sliced_utf8_string("") == {:ok, [""], "", %{}, {1, 0}, 0}
    end

    test "returns ok/error with max" do
      assert max_sliced_utf8_string("1") == {:ok, [""], "1", %{}, {1, 0}, 0}
      assert max_sliced_utf8_string("áé") == {:ok, ["áé"], "", %{}, {1, 0}, 4}
      assert max_sliced_utf8_string("áéâ1") == {:ok, ["áéâ"], "1", %{}, {1, 0}, 6}
      assert max_sliced_utf8_string("áéâa") == {:ok, ["áéâ"], "a", %{}, {1, 0}, 6}
    end

    test "returns ok/error with min/max" do
      assert min_max_sliced_utf8_string("á") == {:error, @error, "á", %{}, {1, 0}, 0}
      assert min_max_sliced_utf8_string("áé") == {:ok, ["áé"], "", %{}, {1, 0}, 4}
      assert min_max_sliced_utf8_string("áéâa") == {:ok, ["áéâ"], "a", %{}, {1, 0}, 6}
    end

    test "does not slice past a newline" do
      assert not_newline_utf8_string("aé\nb") == {:ok, ["aé"], "\nb", %{}, {1, 0}, 3}
    end
  end

  describe "ascii_string/3 over a newline-free range nested in other combinators" do
    defparsecp :lookahead_sliced,
               lookahead(ascii_string([?a..?z], min: 2)) |> concat(string("ab"))

    defparsecp :lookahead_not_sliced,
               lookahead_not(ascii_string([?a..?z], min: 2)) |> concat(string("12"))

    defparsecp :choice_sliced,
               choice([ascii_string([?a..?z], min: 2), ascii_string([?0..?9], min: 2)])

    # These combinators build their error message from the labels of what they
    # wrap. A repeated character class names the class once, regardless of `min`.
    @lower "ASCII character in the range \"a\" to \"z\""
    @digit "ASCII character in the range \"0\" to \"9\""

    test "lookahead names the character class once" do
      assert lookahead_sliced("abc") == {:ok, ["ab"], "c", %{}, {1, 0}, 2}

      assert lookahead_sliced("1ab") ==
               {:error, "expected " <> @lower, "1ab", %{}, {1, 0}, 0}

      assert lookahead_sliced("a") == {:error, "expected " <> @lower, "a", %{}, {1, 0}, 0}
    end

    test "lookahead_not names the character class once" do
      assert lookahead_not_sliced("12") == {:ok, ["12"], "", %{}, {1, 0}, 2}

      assert lookahead_not_sliced("ab12") ==
               {:error, "did not expect " <> @lower, "ab12", %{}, {1, 0}, 0}
    end

    test "choice names each character class once" do
      assert choice_sliced("abc") == {:ok, ["abc"], "", %{}, {1, 0}, 3}
      assert choice_sliced("12x") == {:ok, ["12"], "x", %{}, {1, 0}, 2}

      assert choice_sliced("!") ==
               {:error, "expected #{@lower} or #{@digit}", "!", %{}, {1, 0}, 0}
    end
  end

  describe "ignore/2 combinator at compile time" do
    defparsecp :compile_ignore, ignore(string("TO"))
    defparsecp :compile_ignore_with_newline, ignore(string("T\nO"))

    test "returns ok/error" do
      assert compile_ignore("TO") == {:ok, [], "", %{}, {1, 0}, 2}
      assert compile_ignore("TOC") == {:ok, [], "C", %{}, {1, 0}, 2}
      assert compile_ignore("AO") == {:error, "expected string \"TO\"", "AO", %{}, {1, 0}, 0}
    end

    test "properly counts newlines" do
      assert compile_ignore_with_newline("T\nO") == {:ok, [], "", %{}, {2, 2}, 3}
      assert compile_ignore_with_newline("T\nOC") == {:ok, [], "C", %{}, {2, 2}, 3}

      assert compile_ignore_with_newline("A\nO") ==
               {:error, "expected string \"T\\nO\"", "A\nO", %{}, {1, 0}, 0}
    end

    test "is bound" do
      assert bound?(ignore(string("T")))
    end
  end

  describe "ignore/2 combinator at runtime" do
    defparsecp :runtime_ignore,
               ascii_char([?a..?z])
               |> times(min: 1)
               |> ignore()

    defparsecp :ignore_one,
               ascii_char([])
               |> times(1)
               |> ignore

    defcombinatorp :separator, string("\n") |> post_traverse(:mark_separator)

    defparsecp :discard_traversals,
               ignore(post_traverse(string("a"), :mark_separator))
               |> replace(pre_traverse(string("b"), :mark_separator), :token)

    defp mark_separator(rest, tokens, context, _line, _offset) do
      {rest, tokens, Map.put(context, :separator, true)}
    end

    defparsecp :ignore_separator,
               string("a")
               |> ignore(parsec(:separator))
               |> string("b")

    defparsecp :ignore_fallback,
               string("a")
               |> choice([
                 ignore(parsec(:separator) |> string("!")),
                 string("\nb")
               ])

    test "returns ok/error" do
      assert runtime_ignore("abc") == {:ok, [], "", %{}, {1, 0}, 3}
      error = "expected ASCII character in the range \"a\" to \"z\""
      assert runtime_ignore("1bc") == {:error, error, "1bc", %{}, {1, 0}, 0}
    end

    test "ignore one" do
      assert ignore_one("abc") == {:ok, [], "bc", %{}, {1, 0}, 1}
      error = "expected ASCII character"
      assert ignore_one("") == {:error, error, "", %{}, {1, 0}, 0}
    end

    test "ignoring a parsec preserves earlier tokens and propagates its context and position" do
      assert ignore_separator("a\nb") == {:ok, ["a", "b"], "", %{separator: true}, {2, 2}, 3}
      assert ignore_separator("ab") == {:error, "expected string \"\\n\"", "b", %{}, {1, 0}, 1}
    end

    test "ignore and replace skip traversals applied directly to the discarded tokens" do
      assert discard_traversals("ab") == {:ok, [:token], "", %{}, {1, 0}, 2}
    end

    test "backtracking out of ignore restores tokens, context and position" do
      assert ignore_fallback("a\nb") == {:ok, ["a", "\nb"], "", %{}, {2, 2}, 3}
      assert ignore_fallback("a\n!") == {:ok, ["a"], "", %{separator: true}, {2, 2}, 3}
    end

    test "is not bound" do
      assert not_bound?(ascii_char([?a..?z]) |> times(min: 1) |> ignore())
    end
  end

  describe "replace/3 combinator at compile time" do
    defparsecp :compile_replace, replace(string("TO"), "OTHER")
    defparsecp :compile_replace_with_newline, replace(string("T\nO"), "OTHER")
    defparsecp :compile_replace_empty, replace(empty(), "OTHER")

    test "returns ok/error" do
      assert compile_replace("TO") == {:ok, ["OTHER"], "", %{}, {1, 0}, 2}
      assert compile_replace("TOC") == {:ok, ["OTHER"], "C", %{}, {1, 0}, 2}
      assert compile_replace("AO") == {:error, "expected string \"TO\"", "AO", %{}, {1, 0}, 0}
    end

    test "can replace empty" do
      assert compile_replace_empty("TO") == {:ok, ["OTHER"], "TO", %{}, {1, 0}, 0}
    end

    test "an unconditional empty match needs no error clause" do
      {defs, _} = NimbleParsec.Compiler.compile(:empty_match, replace(empty(), "OTHER"), [])
      assert length(defs) == 2
    end

    test "properly counts newlines" do
      assert compile_replace_with_newline("T\nO") == {:ok, ["OTHER"], "", %{}, {2, 2}, 3}
      assert compile_replace_with_newline("T\nOC") == {:ok, ["OTHER"], "C", %{}, {2, 2}, 3}

      assert compile_replace_with_newline("A\nO") ==
               {:error, "expected string \"T\\nO\"", "A\nO", %{}, {1, 0}, 0}
    end

    test "is bound" do
      assert bound?(replace(string("T"), "OTHER"))
      assert bound?(replace(empty(), "OTHER"))
    end
  end

  describe "replace/2 combinator at runtime" do
    defparsecp :runtime_replace,
               ascii_char([?a..?z])
               |> times(min: 1)
               |> replace("OTHER")

    defparsecp :nested_replace,
               string("[")
               |> replace(repeat(replace(parsec(:separator), :inner)), {:outer, 1, 2})
               |> string("]"),
               inline: true

    test "nested replacements emit only the outer value, even for zero matches" do
      assert nested_replace("[\n\n]") ==
               {:ok, ["[", {:outer, 1, 2}, "]"], "", %{separator: true}, {3, 3}, 4}

      assert nested_replace("[]") == {:ok, ["[", {:outer, 1, 2}, "]"], "", %{}, {1, 0}, 2}
    end

    test "returns ok/error" do
      assert runtime_replace("abc") == {:ok, ["OTHER"], "", %{}, {1, 0}, 3}
      error = "expected ASCII character in the range \"a\" to \"z\""
      assert runtime_replace("1bc") == {:error, error, "1bc", %{}, {1, 0}, 0}
    end

    test "is not bound" do
      assert not_bound?(ascii_char([?a..?z]) |> times(min: 1) |> replace("OTHER"))
    end
  end

  describe "label/3 combinator at compile time" do
    defparsecp :compile_label, label(string("TO"), "label")
    defparsecp :compile_label_with_newline, label(string("T\nO"), "label")

    test "returns ok/error" do
      assert compile_label("TO") == {:ok, ["TO"], "", %{}, {1, 0}, 2}
      assert compile_label("TOC") == {:ok, ["TO"], "C", %{}, {1, 0}, 2}
      assert compile_label("AO") == {:error, "expected label", "AO", %{}, {1, 0}, 0}
    end

    test "properly counts newlines" do
      assert compile_label_with_newline("T\nO") == {:ok, ["T\nO"], "", %{}, {2, 2}, 3}
      assert compile_label_with_newline("T\nOC") == {:ok, ["T\nO"], "C", %{}, {2, 2}, 3}

      assert compile_label_with_newline("A\nO") ==
               {:error, "expected label", "A\nO", %{}, {1, 0}, 0}
    end

    test "is bound" do
      assert bound?(label(string("T"), "label"))
    end
  end

  describe "label/3 combinator at runtime" do
    defparsecp :runtime_label,
               label(times(ascii_char([?a..?z]), min: 1), "first label")
               |> label(times(ascii_char([?A..?Z]), min: 1), "second label")
               |> times(ascii_char([?0..?9]), min: 1)
               |> label("third label")

    test "returns ok/error" do
      assert runtime_label("aA0") == {:ok, [?a, ?A, ?0], "", %{}, {1, 0}, 3}

      error = "expected first label while processing third label"
      assert runtime_label("+A0") == {:error, error, "+A0", %{}, {1, 0}, 0}

      error = "expected second label while processing third label"
      assert runtime_label("a+0") == {:error, error, "+0", %{}, {1, 0}, 1}

      error = "expected third label"
      assert runtime_label("aA+") == {:error, error, "+", %{}, {1, 0}, 2}
    end

    test "is not bound" do
      assert not_bound?(ascii_char([?a..?z]) |> repeat() |> label("label"))
    end
  end

  describe "remote post_traverse/3 combinator" do
    @three_ascii_letters times(ascii_char([?a..?z]), min: 3)

    defparsecp :remote_post_traverse,
               string("T")
               |> integer(2)
               |> post_traverse(@three_ascii_letters, {__MODULE__, :public_join_and_wrap, ["-"]})
               |> integer(2)

    defparsecp :remote_post_traverse_error_when_last_is_z,
               post_traverse(@three_ascii_letters, {__MODULE__, :error_when_last_is_z, []})

    defparsecp :remote_post_traverse_lookahead,
               @three_ascii_letters
               |> wrap()
               |> post_traverse(string("#"), {__MODULE__, :from_code_to_code, []})
               |> integer(2)

    test "returns ok/error" do
      assert remote_post_traverse("T12abc34") ==
               {:ok, ["T", 12, "99-98-97", 34], "", %{}, {1, 0}, 8}

      error =
        "expected string \"T\", followed by ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

      assert remote_post_traverse("Tabc34") == {:error, error, "Tabc34", %{}, {1, 0}, 0}

      error =
        "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

      assert remote_post_traverse("T12abcdf") == {:error, error, "", %{}, {1, 0}, 8}

      error =
        "expected ASCII character in the range \"a\" to \"z\", followed by ASCII character in the range \"a\" to \"z\", followed by ASCII character in the range \"a\" to \"z\""

      assert remote_post_traverse("T12ab34") == {:error, error, "ab34", %{}, {1, 0}, 3}
    end

    test "returns error from traversal" do
      assert remote_post_traverse_error_when_last_is_z("abcdef") ==
               {:ok, ~c"abcdef", "", %{}, {1, 0}, 6}

      assert remote_post_traverse_error_when_last_is_z("abcdez") ==
               {:error, "last is z", "", %{}, {1, 0}, 6}
    end

    test "post traverrse with rest lookahead" do
      assert remote_post_traverse_lookahead("abcdef#XcanbeanythingX12") ==
               {:ok, [~c"abcdef", {"X", "canbeanything"}, 12], "", %{}, {1, 0}, 9}

      assert remote_post_traverse_lookahead("abcdef#ZcanbeanythingZ12") ==
               {:ok, [~c"abcdef", {"Z", "canbeanything"}, 12], "", %{}, {1, 0}, 9}

      assert remote_post_traverse_lookahead("abcdef#Zcanbeanything") ==
               {:error, "missing closing Z", "Zcanbeanything", %{}, {1, 0}, 7}
    end

    test "is not bound" do
      combinator = post_traverse(@three_ascii_letters, {__MODULE__, :public_join_and_wrap, ["-"]})
      assert not_bound?(combinator)
    end
  end

  describe "local post_traverse/3 combinator" do
    @three_ascii_letters times(ascii_char([?a..?z]), min: 3)

    defparsecp :local_post_traverse,
               string("T")
               |> integer(2)
               |> post_traverse(@three_ascii_letters, {:private_join_and_wrap, ["-"]})
               |> integer(2)

    defparsecp :local_post_traverse_error_when_last_is_z,
               post_traverse(@three_ascii_letters, {__MODULE__, :error_when_last_is_z, []})

    test "returns ok/error" do
      assert local_post_traverse("T12abc34") ==
               {:ok, ["T", 12, "99-98-97", 34], "", %{}, {1, 0}, 8}

      error =
        "expected string \"T\", followed by ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

      assert local_post_traverse("Tabc34") == {:error, error, "Tabc34", %{}, {1, 0}, 0}

      error =
        "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

      assert local_post_traverse("T12abcdf") == {:error, error, "", %{}, {1, 0}, 8}

      error =
        "expected ASCII character in the range \"a\" to \"z\", followed by ASCII character in the range \"a\" to \"z\", followed by ASCII character in the range \"a\" to \"z\""

      assert local_post_traverse("T12ab34") == {:error, error, "ab34", %{}, {1, 0}, 3}
    end

    test "returns error from traversal" do
      assert local_post_traverse_error_when_last_is_z("abcdef") ==
               {:ok, ~c"abcdef", "", %{}, {1, 0}, 6}

      assert local_post_traverse_error_when_last_is_z("abcdez") ==
               {:error, "last is z", "", %{}, {1, 0}, 6}
    end

    test "is not bound" do
      assert not_bound?(post_traverse(@three_ascii_letters, {:private_join_and_wrap, ["-"]}))
    end
  end

  describe "remote pre_traverse/3 combinator" do
    @three_ascii_letters times(ascii_char([?a..?z]), min: 3)

    defparsecp :remote_pre_traverse,
               string("T")
               |> integer(2)
               |> pre_traverse(@three_ascii_letters, {__MODULE__, :public_join_and_wrap, ["-"]})
               |> integer(2)

    defparsecp :remote_pre_traverse_error_when_last_is_z,
               pre_traverse(@three_ascii_letters, {__MODULE__, :error_when_last_is_z, []})

    test "returns ok/error" do
      assert remote_pre_traverse("T12abc34") ==
               {:ok, ["T", 12, "99-98-97", 34], "", %{}, {1, 0}, 8}

      error =
        "expected string \"T\", followed by ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

      assert remote_pre_traverse("Tabc34") == {:error, error, "Tabc34", %{}, {1, 0}, 0}

      error =
        "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

      assert remote_pre_traverse("T12abcdf") == {:error, error, "", %{}, {1, 0}, 8}

      error =
        "expected ASCII character in the range \"a\" to \"z\", followed by ASCII character in the range \"a\" to \"z\", followed by ASCII character in the range \"a\" to \"z\""

      assert remote_pre_traverse("T12ab34") == {:error, error, "ab34", %{}, {1, 0}, 3}
    end

    test "returns error from traversal" do
      assert remote_pre_traverse_error_when_last_is_z("abcdef") ==
               {:ok, ~c"abcdef", "", %{}, {1, 0}, 6}

      assert remote_pre_traverse_error_when_last_is_z("abcdez") ==
               {:error, "last is z", "", %{}, {1, 0}, 6}
    end

    test "is not bound" do
      combinator = pre_traverse(@three_ascii_letters, {__MODULE__, :public_join_and_wrap, ["-"]})
      assert not_bound?(combinator)
    end
  end

  describe "local pre_traverse/3 combinator" do
    @three_ascii_letters times(ascii_char([?a..?z]), min: 3)

    defparsecp :local_pre_traverse,
               string("T")
               |> integer(2)
               |> pre_traverse(@three_ascii_letters, {:private_join_and_wrap, ["-"]})
               |> integer(2)

    defparsecp :local_pre_traverse_error_when_last_is_z,
               pre_traverse(@three_ascii_letters, {__MODULE__, :error_when_last_is_z, []})

    test "returns ok/error" do
      assert local_pre_traverse("T12abc34") ==
               {:ok, ["T", 12, "99-98-97", 34], "", %{}, {1, 0}, 8}

      error =
        "expected string \"T\", followed by ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

      assert local_pre_traverse("Tabc34") == {:error, error, "Tabc34", %{}, {1, 0}, 0}

      error =
        "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

      assert local_pre_traverse("T12abcdf") == {:error, error, "", %{}, {1, 0}, 8}

      error =
        "expected ASCII character in the range \"a\" to \"z\", followed by ASCII character in the range \"a\" to \"z\", followed by ASCII character in the range \"a\" to \"z\""

      assert local_pre_traverse("T12ab34") == {:error, error, "ab34", %{}, {1, 0}, 3}
    end

    test "returns error from traversal" do
      assert local_pre_traverse_error_when_last_is_z("abcdef") ==
               {:ok, ~c"abcdef", "", %{}, {1, 0}, 6}

      assert local_pre_traverse_error_when_last_is_z("abcdez") ==
               {:error, "last is z", "", %{}, {1, 0}, 6}
    end

    test "is not bound" do
      assert not_bound?(pre_traverse(@three_ascii_letters, {:private_join_and_wrap, ["-"]}))
    end
  end

  describe "pre_traverse/3 and post_traverse/3 locations" do
    defparsecp :bound_pre_and_post_traverse,
               string("ok")
               |> pre_traverse({:location, [:pre_traverse]})
               |> post_traverse({:location, [:post_traverse]})

    defparsecp :unbound_pre_and_post_traverse,
               integer(min: 2)
               |> pre_traverse({:location, [:pre_traverse]})
               |> post_traverse({:location, [:post_traverse]})

    test "when bound" do
      assert bound_pre_and_post_traverse("ok") ==
               {:ok, [{:post_traverse, [{:pre_traverse, ["ok"], {1, 0}, 0}], {1, 0}, 2}], "", %{},
                {1, 0}, 2}
    end

    test "when unbound" do
      assert unbound_pre_and_post_traverse("12") ==
               {:ok, [{:post_traverse, [{:pre_traverse, [12], {1, 0}, 0}], {1, 0}, 2}], "", %{},
                {1, 0}, 2}
    end
  end

  describe "lookahead/2" do
    defparsecp :lookahead_with_choice_digits_first,
               choice([
                 ascii_char([]) |> lookahead(integer(min: 1)) |> tag(:first),
                 ascii_char([]) |> lookahead(ascii_char([?a..?z])) |> tag(:second)
               ])

    defparsecp :lookahead_with_choice_digits_last,
               choice([
                 ascii_char([]) |> tag(:first) |> lookahead(ascii_char([?a..?z])),
                 ascii_char([]) |> tag(:second) |> lookahead(integer(min: 1))
               ])

    defparsecp :lookahead_with_inner_choice,
               ascii_char([]) |> lookahead(choice([ascii_char([?a..?c]), ascii_char([?d..?f])]))

    defparsecp :lookahead_with_times,
               times(ascii_char([]) |> lookahead(ascii_char([?0..?9])), min: 1)

    defparsecp :lookahead_with_inner_compound_combinator,
               lookahead(utf8_char([?a]) |> utf8_char([?b]) |> utf8_char([?c]))

    defparsecp :nested_lookahead_with_inner_compound_combinator,
               lookahead(
                 utf8_char([?a])
                 |> lookahead(utf8_char([?b]) |> utf8_char([?c]))
               )

    test "matches inner combinators in order" do
      assert lookahead_with_inner_compound_combinator("abc") ==
               {:ok, [], "abc", %{}, {1, 0}, 0}

      assert nested_lookahead_with_inner_compound_combinator("abc") ==
               {:ok, [], "abc", %{}, {1, 0}, 0}
    end

    test "aborts choice on no match" do
      assert lookahead_with_choice_digits_first("a0") ==
               {:ok, [first: ~c"a"], "0", %{}, {1, 0}, 1}

      assert lookahead_with_choice_digits_first("aa") ==
               {:ok, [second: ~c"a"], "a", %{}, {1, 0}, 1}

      assert lookahead_with_choice_digits_last("a0") ==
               {:ok, [second: ~c"a"], "0", %{}, {1, 0}, 1}

      assert lookahead_with_choice_digits_last("aa") == {:ok, [first: ~c"a"], "a", %{}, {1, 0}, 1}
    end

    test "with inner choice" do
      assert lookahead_with_inner_choice("aa") == {:ok, ~c"a", "a", %{}, {1, 0}, 1}
      assert lookahead_with_inner_choice("af") == {:ok, ~c"a", "f", %{}, {1, 0}, 1}

      assert lookahead_with_inner_choice("az") ==
               {:error,
                "expected ASCII character in the range \"a\" to \"c\" or ASCII character in the range \"d\" to \"f\"",
                "z", %{}, {1, 0}, 1}
    end

    test "aborts times" do
      assert lookahead_with_times("a") ==
               {:error, "expected ASCII character in the range \"0\" to \"9\"", "", %{}, {1, 0},
                1}

      assert lookahead_with_times("a0") == {:ok, ~c"a", "0", %{}, {1, 0}, 1}

      assert lookahead_with_times("aa0") ==
               {:error, "expected ASCII character in the range \"0\" to \"9\"", "a0", %{}, {1, 0},
                1}
    end
  end

  describe "lookahead_not/2" do
    defparsecp :lookahead_not_with_choice_digits_first,
               choice([
                 ascii_char([]) |> lookahead_not(integer(min: 1)) |> tag(:first),
                 ascii_char([]) |> lookahead_not(ascii_char([?a..?z])) |> tag(:second)
               ])

    defparsecp :lookahead_not_with_choice_digits_last,
               choice([
                 ascii_char([]) |> tag(:first) |> lookahead_not(ascii_char([?a..?z])),
                 ascii_char([]) |> tag(:second) |> lookahead_not(integer(min: 1))
               ])

    defparsecp :lookahead_not_with_inner_choice,
               ascii_char([])
               |> lookahead_not(choice([ascii_char([?a..?c]), ascii_char([?d..?f])]))

    defparsecp :lookahead_not_with_times,
               times(ascii_char([]) |> lookahead_not(ascii_char([?0..?9])), min: 1)

    defparsecp :lookahead_not_repeat_until,
               repeat(lookahead_not(string("3")) |> ascii_char([?0..?9]) |> ascii_char([?0..?9]))

    defparsecp :lookahead_not_with_inner_compound_combinator,
               lookahead_not(utf8_char([?a]) |> utf8_char([?b]))

    defparsecp :nested_lookahead_not_with_inner_compound_combinator,
               lookahead_not(
                 utf8_char([?a])
                 |> lookahead(utf8_char([?b]) |> utf8_char([?c]))
               )

    test "matches inner combinators in order" do
      assert lookahead_not_with_inner_compound_combinator("ab") ==
               {:error,
                "did not expect utf8 codepoint equal to \"a\", followed by utf8 codepoint equal to \"b\"",
                "ab", %{}, {1, 0}, 0}

      assert nested_lookahead_not_with_inner_compound_combinator("abc") ==
               {:error,
                "did not expect utf8 codepoint equal to \"a\", followed by utf8 codepoint equal to \"b\", followed by utf8 codepoint equal to \"c\"",
                "abc", %{}, {1, 0}, 0}
    end

    test "aborts choice on match" do
      assert lookahead_not_with_choice_digits_first("a0") ==
               {:ok, [second: ~c"a"], "0", %{}, {1, 0}, 1}

      assert lookahead_not_with_choice_digits_first("aa") ==
               {:ok, [first: ~c"a"], "a", %{}, {1, 0}, 1}

      assert lookahead_not_with_choice_digits_last("a0") ==
               {:ok, [first: ~c"a"], "0", %{}, {1, 0}, 1}

      assert lookahead_not_with_choice_digits_last("aa") ==
               {:ok, [second: ~c"a"], "a", %{}, {1, 0}, 1}
    end

    test "with inner choice" do
      assert lookahead_not_with_inner_choice("az") == {:ok, ~c"a", "z", %{}, {1, 0}, 1}

      assert lookahead_not_with_inner_choice("aa") ==
               {:error,
                "did not expect ASCII character in the range \"a\" to \"c\" or ASCII character in the range \"d\" to \"f\"",
                "a", %{}, {1, 0}, 1}

      assert lookahead_not_with_inner_choice("af") ==
               {:error,
                "did not expect ASCII character in the range \"a\" to \"c\" or ASCII character in the range \"d\" to \"f\"",
                "f", %{}, {1, 0}, 1}
    end

    test "aborts times" do
      assert lookahead_not_with_times("a0") ==
               {:error, "did not expect ASCII character in the range \"0\" to \"9\"", "0", %{},
                {1, 0}, 1}

      assert lookahead_not_with_times("aa0") == {:ok, ~c"a", "a0", %{}, {1, 0}, 1}
      assert lookahead_not_with_times("aaa0") == {:ok, ~c"aa", "a0", %{}, {1, 0}, 2}
    end

    test "repeaet_until" do
      assert lookahead_not_repeat_until("1245") == {:ok, [?1, ?2, ?4, ?5], "", %{}, {1, 0}, 4}
      assert lookahead_not_repeat_until("12345") == {:ok, [?1, ?2], "345", %{}, {1, 0}, 2}
      assert lookahead_not_repeat_until("135") == {:ok, [?1, ?3], "5", %{}, {1, 0}, 2}
      assert lookahead_not_repeat_until("312") == {:ok, [], "312", %{}, {1, 0}, 0}
      assert lookahead_not_repeat_until("a123") == {:ok, [], "a123", %{}, {1, 0}, 0}
    end
  end

  describe "line/2 combinator" do
    defparsecp :ascii_line,
               ascii_char([])
               |> ascii_char([])
               |> ascii_char([])
               |> line()

    test "returns ok/error" do
      assert ascii_line("abc") == {:ok, [{[?a, ?b, ?c], {1, 0}}], "", %{}, {1, 0}, 3}
      assert ascii_line("a\nc") == {:ok, [{[?a, ?\n, ?c], {2, 2}}], "", %{}, {2, 2}, 3}
    end
  end

  describe "byte_offset/2 combinator" do
    defparsecp :ascii_byte_offset,
               ascii_char([])
               |> ascii_char([])
               |> ascii_char([])
               |> byte_offset()

    test "returns ok/error" do
      assert ascii_byte_offset("abc") == {:ok, [{[?a, ?b, ?c], 3}], "", %{}, {1, 0}, 3}
      assert ascii_byte_offset("a\nc") == {:ok, [{[?a, ?\n, ?c], 3}], "", %{}, {2, 2}, 3}
    end
  end

  describe "wrap/2 combinator" do
    defparsecp :two_integers_wrapped,
               integer(1)
               |> integer(1)
               |> wrap()

    @error "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

    test "returns ok/error" do
      assert two_integers_wrapped("12") == {:ok, [[1, 2]], "", %{}, {1, 0}, 2}
      assert two_integers_wrapped("123") == {:ok, [[1, 2]], "3", %{}, {1, 0}, 2}
      assert two_integers_wrapped("a12") == {:error, @error, "a12", %{}, {1, 0}, 0}
    end
  end

  describe "tag/3 combinator" do
    defparsecp :two_integers_tagged,
               integer(1)
               |> integer(1)
               |> tag(:ints)

    @error "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

    test "returns ok/error" do
      assert two_integers_tagged("12") == {:ok, [{:ints, [1, 2]}], "", %{}, {1, 0}, 2}
      assert two_integers_tagged("123") == {:ok, [{:ints, [1, 2]}], "3", %{}, {1, 0}, 2}
      assert two_integers_tagged("a12") == {:error, @error, "a12", %{}, {1, 0}, 0}
    end
  end

  describe "unwrap_and_tag/3 combinator" do
    defparsecp :maybe_two_integers_unwrapped_and_tagged,
               integer(1)
               |> optional(integer(1))
               |> unwrap_and_tag(:ints)

    @error "expected ASCII character in the range \"0\" to \"9\""

    test "returns ok/error" do
      assert maybe_two_integers_unwrapped_and_tagged("1") ==
               {:ok, [{:ints, 1}], "", %{}, {1, 0}, 1}

      assert maybe_two_integers_unwrapped_and_tagged("a") == {:error, @error, "a", %{}, {1, 0}, 0}

      assert_raise RuntimeError,
                   ~r"unwrap_and_tag/3 expected a single token, got: \[1, 2\]",
                   fn -> maybe_two_integers_unwrapped_and_tagged("12") end
    end
  end

  describe "debug/2 combinator" do
    defparsecp :two_integers_debugged,
               integer(1)
               |> integer(1)
               |> debug()

    @error "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\""

    test "returns ok/error" do
      debug =
        capture_io(fn ->
          assert two_integers_debugged("123") == {:ok, [1, 2], "3", %{}, {1, 0}, 2}
        end)

      assert debug == """
             == DEBUG ==
             Bin: "3"
             Acc: [1, 2]
             Ctx: %{}
             Lin: {1, 0}
             Off: 0

             """
    end
  end

  describe "remote map/3 combinator" do
    defparsecp :remote_map,
               ascii_char([?a..?z])
               |> ascii_char([?a..?z])
               |> ascii_char([?a..?z])
               |> map({Integer, :to_string, []})

    defparsecp :empty_map, map(empty(), {Integer, :to_string, []})

    test "returns ok/error" do
      assert remote_map("abc") == {:ok, ["97", "98", "99"], "", %{}, {1, 0}, 3}
      assert remote_map("abcd") == {:ok, ["97", "98", "99"], "d", %{}, {1, 0}, 3}
      assert {:error, _, "1abcd", %{}, {1, 0}, 0} = remote_map("1abcd")
    end

    test "can map empty" do
      assert empty_map("abc") == {:ok, [], "abc", %{}, {1, 0}, 0}
    end
  end

  describe "local map/3 combinator" do
    defparsecp :local_map,
               ascii_char([?a..?z])
               |> ascii_char([?a..?z])
               |> ascii_char([?a..?z])
               |> map({:local_to_string, []})

    test "returns ok/error" do
      assert local_map("abc") == {:ok, ["97", "98", "99"], "", %{}, {1, 0}, 3}
      assert local_map("abcd") == {:ok, ["97", "98", "99"], "d", %{}, {1, 0}, 3}
      assert {:error, _, "1abcd", %{}, {1, 0}, 0} = local_map("1abcd")
    end

    defp local_to_string(arg) do
      Integer.to_string(arg)
    end
  end

  describe "remote reduce/3 combinator" do
    defparsecp :remote_reduce,
               ascii_char([?a..?z])
               |> ascii_char([?a..?z])
               |> ascii_char([?a..?z])
               |> reduce({Enum, :join, ["-"]})

    defparsecp :empty_reduce, reduce(empty(), {Enum, :join, ["-"]})

    test "returns ok/error" do
      assert remote_reduce("abc") == {:ok, ["97-98-99"], "", %{}, {1, 0}, 3}
      assert remote_reduce("abcd") == {:ok, ["97-98-99"], "d", %{}, {1, 0}, 3}
      assert {:error, _, "1abcd", %{}, {1, 0}, 0} = remote_reduce("1abcd")
    end

    test "can reduce empty" do
      assert empty_reduce("abc") == {:ok, [""], "abc", %{}, {1, 0}, 0}
    end
  end

  describe "local reduce/3 combinator" do
    defparsecp :local_reduce,
               ascii_char([?a..?z])
               |> ascii_char([?a..?z])
               |> ascii_char([?a..?z])
               |> reduce({:local_join, ["-"]})

    test "returns ok/error" do
      assert local_reduce("abc") == {:ok, ["97-98-99"], "", %{}, {1, 0}, 3}
      assert local_reduce("abcd") == {:ok, ["97-98-99"], "d", %{}, {1, 0}, 3}
      assert {:error, _, "1abcd", %{}, {1, 0}, 0} = local_reduce("1abcd")
    end

    defp local_join(list, joiner) do
      Enum.join(list, joiner)
    end
  end

  describe "concat/2 combinator" do
    defparsecp :concat_digit_upper_lower_plus,
               concat(
                 concat(ascii_char([?0..?9]), ascii_char([?A..?Z])),
                 concat(ascii_char([?a..?z]), ascii_char([?+..?+]))
               )

    test "returns ok/error" do
      assert concat_digit_upper_lower_plus("1Az+") == {:ok, [?1, ?A, ?z, ?+], "", %{}, {1, 0}, 4}
    end
  end

  describe "repeat/2 combinator" do
    defparsecp :repeat_digits, repeat(ascii_char([?0..?9]) |> ascii_char([?0..?9]))

    delimiter = choice([string("]"), string(")")])

    defparsecp :repeat_escaped,
               string("[")
               |> repeat(lookahead_not(delimiter) |> choice([string("\\]"), utf8_char([])]))
               |> concat(delimiter)

    pair = choice([string("a"), string("b")]) |> string("!")
    defparsecp :repeat_pair, repeat(pair)
    defparsecp :times_pair, times(pair, max: 3)

    test "repeated choices stop before the lookahead delimiter" do
      assert repeat_escaped("[á\\]\n]x") ==
               {:ok, ["[", ?á, "\\]", ?\n, "]"], "x", %{}, {2, 6}, 7}

      assert repeat_escaped("[a)b") == {:ok, ["[", ?a, ")"], "b", %{}, {1, 0}, 3}
    end

    test "failure after a choice rolls back the whole iteration" do
      assert repeat_pair("a!b?") == {:ok, ["a", "!"], "b?", %{}, {1, 0}, 2}
      assert times_pair("a!b?") == {:ok, ["a", "!"], "b?", %{}, {1, 0}, 2}
    end

    ascii_to_string = map(ascii_char([?0..?9]), :to_string)
    defparsecp :repeat_digits_to_string, repeat(ascii_to_string)

    defparsecp :repeat_digits_to_same_inner,
               repeat(map(ascii_to_string, {String, :to_integer, []}))

    defparsecp :repeat_digits_to_same_outer,
               map(repeat(ascii_to_string), {String, :to_integer, []})

    defparsecp :repeat_double_digits_to_string,
               repeat(
                 concat(
                   map(ascii_char([?0..?9]), :to_string),
                   map(ascii_char([?0..?9]), :to_string)
                 )
               )

    test "returns ok/error" do
      assert repeat_digits("12") == {:ok, [?1, ?2], "", %{}, {1, 0}, 2}
      assert repeat_digits("123") == {:ok, [?1, ?2], "3", %{}, {1, 0}, 2}
      assert repeat_digits("a123") == {:ok, [], "a123", %{}, {1, 0}, 0}
    end

    test "returns ok/error with map" do
      assert repeat_digits_to_string("123") == {:ok, ["49", "50", "51"], "", %{}, {1, 0}, 3}
    end

    test "returns ok/error with inner and outer map" do
      assert repeat_digits_to_same_inner("123") == {:ok, [?1, ?2, ?3], "", %{}, {1, 0}, 3}
      assert repeat_digits_to_same_outer("123") == {:ok, [?1, ?2, ?3], "", %{}, {1, 0}, 3}
    end

    test "returns ok/error with concat map" do
      assert repeat_double_digits_to_string("12") == {:ok, ["49", "50"], "", %{}, {1, 0}, 2}
      assert repeat_double_digits_to_string("123") == {:ok, ["49", "50"], "3", %{}, {1, 0}, 2}
      assert repeat_double_digits_to_string("a123") == {:ok, [], "a123", %{}, {1, 0}, 0}
    end
  end

  describe "repeat_while/3 combinator" do
    defparsecp :repeat_while_digits,
               repeat_while(
                 ascii_char([?0..?9]) |> ascii_char([?0..?9]),
                 {__MODULE__, :not_3, []}
               )

    ascii_to_string = map(ascii_char([?0..?9]), :to_string)
    defparsecp :repeat_while_digits_to_string, repeat_while(ascii_to_string, {:not_3, []})

    defparsecp :repeat_while_digits_to_same_inner,
               repeat_while(map(ascii_to_string, {String, :to_integer, []}), {:not_3, []})

    defparsecp :repeat_while_digits_to_same_outer,
               map(repeat_while(ascii_to_string, {:not_3, []}), {String, :to_integer, []})

    defparsecp :repeat_while_double_digits_to_string,
               repeat_while(
                 concat(
                   map(ascii_char([?0..?9]), :to_string),
                   map(ascii_char([?0..?9]), :to_string)
                 ),
                 {:not_3, []}
               )

    defparsecp :repeat_while_repeat_digit,
               repeat_while(
                 concat(ascii_char([?a..?z]), repeat(ascii_char([?0..?9]))),
                 {:n_times, []}
               )

    defparsecp :repeat_while_choice,
               repeat_while(choice([string("a"), string("\n")]), {:n_times, []})

    test "a choice restores the saved position and tokens when the callback halts" do
      assert repeat_while_choice("a\nab", context: %{count: 3}) ==
               {:ok, ["a", "\n"], "ab", %{count: 0}, {2, 2}, 2}
    end

    test "returns ok/error" do
      assert repeat_while_digits("1245") == {:ok, [?1, ?2, ?4, ?5], "", %{}, {1, 0}, 4}
      assert repeat_while_digits("12345") == {:ok, [?1, ?2], "345", %{}, {1, 0}, 2}
      assert repeat_while_digits("135") == {:ok, [?1, ?3], "5", %{}, {1, 0}, 2}
      assert repeat_while_digits("312") == {:ok, [], "312", %{}, {1, 0}, 0}
      assert repeat_while_digits("a123") == {:ok, [], "a123", %{}, {1, 0}, 0}
    end

    test "returns ok/error with map" do
      assert repeat_while_digits_to_string("123") == {:ok, ["49", "50"], "3", %{}, {1, 0}, 2}
      assert repeat_while_digits_to_string("321") == {:ok, [], "321", %{}, {1, 0}, 0}
    end

    test "returns ok/error with inner and outer map" do
      assert repeat_while_digits_to_same_inner("123") == {:ok, [?1, ?2], "3", %{}, {1, 0}, 2}
      assert repeat_while_digits_to_same_outer("123") == {:ok, [?1, ?2], "3", %{}, {1, 0}, 2}

      assert repeat_while_digits_to_same_inner("321") == {:ok, [], "321", %{}, {1, 0}, 0}
      assert repeat_while_digits_to_same_outer("321") == {:ok, [], "321", %{}, {1, 0}, 0}
    end

    test "returns ok/error with concat map" do
      assert repeat_while_double_digits_to_string("12345") ==
               {:ok, ["49", "50"], "345", %{}, {1, 0}, 2}

      assert repeat_while_double_digits_to_string("135") ==
               {:ok, ["49", "51"], "5", %{}, {1, 0}, 2}

      assert repeat_while_double_digits_to_string("312") == {:ok, [], "312", %{}, {1, 0}, 0}
      assert repeat_while_double_digits_to_string("a123") == {:ok, [], "a123", %{}, {1, 0}, 0}
    end

    test "returns ok/error with repeat" do
      assert repeat_while_repeat_digit("a1b2c3d4e5f6g7h8", context: %{count: 3}) ==
               {:ok, ~c"a1b2", "c3d4e5f6g7h8", %{count: 0}, {1, 0}, 4}
    end

    def not_3(<<?3, _::binary>>, %{} = context, {line, line_offset}, byte_offset)
        when is_integer(line) and is_integer(line_offset) and is_integer(byte_offset) do
      {:halt, context}
    end

    def not_3(<<_::binary>>, %{} = context, {line, line_offset}, byte_offset)
        when is_integer(line) and is_integer(line_offset) and is_integer(byte_offset) do
      {:cont, context}
    end

    def n_times(_, context, _, _) do
      if context.count > 0 do
        {:cont, %{context | count: context.count - 1}}
      else
        {:halt, context}
      end
    end
  end

  describe "times/2 combinator" do
    defparsecp :times_digits, times(ascii_char([?0..?9]) |> ascii_char([?0..?9]), max: 4)
    defparsecp :times_choice, times(choice([ascii_char([?0..?4]), ascii_char([?5..?9])]), max: 4)

    words = choice([string("a"), string("bb")])
    defparsecp :two_words, times(words, 2)
    defparsecp :up_to_two_words, times(words, max: 2)

    test "a partial second choice fails only when required" do
      assert two_words("ab") ==
               {:error, ~s(expected string "a" or string "bb"), "b", %{}, {1, 0}, 1}

      assert up_to_two_words("ab") == {:ok, ["a"], "b", %{}, {1, 0}, 1}
    end

    defparsecp :choice_times,
               choice([
                 times(ascii_char([?0..?9]), min: 1, max: 4),
                 times(ascii_char([?a..?z]), min: 1, max: 4)
               ])

    test "returns ok/error when bound" do
      assert times_digits("12") == {:ok, [?1, ?2], "", %{}, {1, 0}, 2}
      assert times_digits("123") == {:ok, [?1, ?2], "3", %{}, {1, 0}, 2}

      assert times_digits("123456789") ==
               {:ok, [?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8], "9", %{}, {1, 0}, 8}

      assert times_digits("1234567890") ==
               {:ok, [?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8], "90", %{}, {1, 0}, 8}

      assert times_digits("12o") == {:ok, [?1, ?2], "o", %{}, {1, 0}, 2}
      assert times_digits("o") == {:ok, [], "o", %{}, {1, 0}, 0}
    end

    test "returns ok/error with choice" do
      assert times_choice("12") == {:ok, [?1, ?2], "", %{}, {1, 0}, 2}
      assert times_choice("123") == {:ok, [?1, ?2, ?3], "", %{}, {1, 0}, 3}
      assert times_choice("12345") == {:ok, [?1, ?2, ?3, ?4], "5", %{}, {1, 0}, 4}
      assert times_choice("12o") == {:ok, [?1, ?2], "o", %{}, {1, 0}, 2}
      assert times_choice("o") == {:ok, [], "o", %{}, {1, 0}, 0}
    end

    @error "expected ASCII character in the range \"0\" to \"9\", followed by ASCII character in the range \"0\" to \"9\" or ASCII character in the range \"a\" to \"z\", followed by ASCII character in the range \"a\" to \"z\""

    test "returns ok/error with outer choice" do
      assert choice_times("12") == {:ok, [?1, ?2], "", %{}, {1, 0}, 2}
      assert choice_times("12a") == {:ok, [?1, ?2], "a", %{}, {1, 0}, 2}
      assert choice_times("12345") == {:ok, [?1, ?2, ?3, ?4], "5", %{}, {1, 0}, 4}
      assert choice_times("ab") == {:ok, [?a, ?b], "", %{}, {1, 0}, 2}
      assert choice_times("ab1") == {:ok, [?a, ?b], "1", %{}, {1, 0}, 2}
      assert choice_times("abcde") == {:ok, [?a, ?b, ?c, ?d], "e", %{}, {1, 0}, 4}
      assert choice_times("+") == {:error, @error, "+", %{}, {1, 0}, 0}
    end
  end

  describe "duplicate/3 combinator" do
    defparsecp :duplicate_twice, ascii_char([?0..?9]) |> duplicate(ascii_char([?a..?z]), 2)
    defparsecp :duplicate_zero, ascii_char([?0..?9]) |> duplicate(ascii_char([?a..?z]), 0)

    test "returns ok/error when bound" do
      assert duplicate_twice("0ab") == {:ok, [?0, ?a, ?b], "", %{}, {1, 0}, 3}
      assert duplicate_zero("0ab") == {:ok, [?0], "ab", %{}, {1, 0}, 1}
    end
  end

  describe "choice/2 combinator" do
    three_ascii_chars = times(ascii_char([?a..?z, ?\n]), 3)

    defparsecp :simple_choice,
               choice([ascii_char([?a..?z]), ascii_char([?A..?Z]), ascii_char([?0..?9])])

    defparsecp :choice_post_traverse,
               choice([
                 post_traverse(three_ascii_chars, {__MODULE__, :error_when_last_is_z, []}),
                 replace(three_ascii_chars, nil)
               ])

    defparsecp :choice_pre_traverse,
               choice([
                 pre_traverse(three_ascii_chars, {__MODULE__, :error_when_last_is_z, []}),
                 replace(three_ascii_chars, nil)
               ])

    defparsecp :choice_quoted_post_traverse,
               choice([
                 quoted_post_traverse(
                   three_ascii_chars,
                   {NimbleParsecTest.QuotedTraversal, :error, []}
                 ),
                 replace(three_ascii_chars, nil)
               ])

    defparsecp :standalone_quoted_post_traverse,
               quoted_post_traverse(
                 three_ascii_chars,
                 {NimbleParsecTest.QuotedTraversal, :error, []}
               )

    defparsecp :choice_post_traverse_without_matching_fallback,
               choice([
                 post_traverse(three_ascii_chars, {__MODULE__, :error_when_last_is_z, []}),
                 string("xyz")
               ])

    defparsecp :choice_label,
               choice([ascii_char([?a..?z]), ascii_char([?A..?Z]), ascii_char([?0..?9])])
               |> label("something")

    defparsecp :choice_inner_repeat,
               choice([repeat(ascii_char([?a..?z])), repeat(ascii_char([?A..?Z]))])

    defparsecp :choice_outer_repeat, repeat(choice([ascii_char([?a..?z]), ascii_char([?A..?Z])]))

    defparsecp :choice_repeat_and_inner_map,
               repeat(
                 choice([
                   map(ascii_char([?a..?z]), :to_string),
                   map(ascii_char([?A..?Z]), :to_string)
                 ])
               )

    defparsecp :choice_repeat_and_maps,
               map(
                 repeat(
                   choice([
                     map(ascii_char([?a..?z]), :to_string),
                     map(ascii_char([?A..?Z]), :to_string)
                   ])
                 ),
                 {String, :to_integer, []}
               )

    defparsecp :choice_with_empty,
               choice([
                 ascii_char([?a..?z]),
                 empty()
               ])

    defparsec :choice_between_integer_or_test,
              choice([
                integer(max: 2),
                string("test")
              ])

    @error "expected ASCII character in the range \"a\" to \"z\" or ASCII character in the range \"A\" to \"Z\" or ASCII character in the range \"0\" to \"9\""

    test "returns ok/error" do
      assert simple_choice("a=") == {:ok, [?a], "=", %{}, {1, 0}, 1}
      assert simple_choice("A=") == {:ok, [?A], "=", %{}, {1, 0}, 1}
      assert simple_choice("0=") == {:ok, [?0], "=", %{}, {1, 0}, 1}
      assert simple_choice("+=") == {:error, @error, "+=", %{}, {1, 0}, 0}
    end

    test "falls back after a post-traversal error" do
      assert choice_post_traverse("a\nc!") == {:ok, ~c"a\nc", "!", %{}, {2, 2}, 3}

      assert choice_post_traverse("a\nz!", context: %{source: :initial}) ==
               {:ok, [nil], "!", %{source: :initial}, {2, 2}, 3}
    end

    test "falls back after a pre-traversal error" do
      assert choice_pre_traverse("a\nz!") == {:ok, [nil], "!", %{}, {2, 2}, 3}
    end

    test "falls back after a quoted traversal error" do
      assert choice_quoted_post_traverse("a\nc!") == {:ok, [nil], "!", %{}, {2, 2}, 3}

      assert standalone_quoted_post_traverse("a\nc!") ==
               {:error, "quoted traversal error", "!", %{}, {2, 2}, 3}
    end

    test "returns a parser error when no branch succeeds after a traversal error" do
      assert {:error, reason, "a\nz!", %{}, {1, 0}, 0} =
               choice_post_traverse_without_matching_fallback("a\nz!")

      assert is_binary(reason)
    end

    @error "expected something"

    test "returns ok/error with wrapping label" do
      assert choice_label("a=") == {:ok, [?a], "=", %{}, {1, 0}, 1}
      assert choice_label("A=") == {:ok, [?A], "=", %{}, {1, 0}, 1}
      assert choice_label("0=") == {:ok, [?0], "=", %{}, {1, 0}, 1}
      assert choice_label("+=") == {:error, @error, "+=", %{}, {1, 0}, 0}
    end

    test "returns ok/error with repeat inside" do
      assert choice_inner_repeat("az") == {:ok, [?a, ?z], "", %{}, {1, 0}, 2}
      assert choice_inner_repeat("AZ") == {:ok, [], "AZ", %{}, {1, 0}, 0}
    end

    test "returns ok/error with repeat outside" do
      assert choice_outer_repeat("az") == {:ok, [?a, ?z], "", %{}, {1, 0}, 2}
      assert choice_outer_repeat("AZ") == {:ok, [?A, ?Z], "", %{}, {1, 0}, 2}
      assert choice_outer_repeat("aAzZ") == {:ok, [?a, ?A, ?z, ?Z], "", %{}, {1, 0}, 4}
    end

    test "returns ok/error with repeat and inner map" do
      assert choice_repeat_and_inner_map("az") == {:ok, ["97", "122"], "", %{}, {1, 0}, 2}
      assert choice_repeat_and_inner_map("AZ") == {:ok, ["65", "90"], "", %{}, {1, 0}, 2}

      assert choice_repeat_and_inner_map("aAzZ") ==
               {:ok, ["97", "65", "122", "90"], "", %{}, {1, 0}, 4}
    end

    test "returns ok/error with repeat and maps" do
      assert choice_repeat_and_maps("az") == {:ok, [?a, ?z], "", %{}, {1, 0}, 2}
      assert choice_repeat_and_maps("AZ") == {:ok, [?A, ?Z], "", %{}, {1, 0}, 2}
      assert choice_repeat_and_maps("aAzZ") == {:ok, [?a, ?A, ?z, ?Z], "", %{}, {1, 0}, 4}
    end

    test "returns ok/error on empty" do
      assert choice_with_empty("az") == {:ok, [?a], "z", %{}, {1, 0}, 1}
      assert choice_with_empty("AZ") == {:ok, [], "AZ", %{}, {1, 0}, 0}
    end

    test "returns ok/error with integer string choice" do
      assert choice_between_integer_or_test("12") == {:ok, [12], "", %{}, {1, 0}, 2}
      assert choice_between_integer_or_test("test") == {:ok, ["test"], "", %{}, {1, 0}, 4}
    end
  end

  describe "optional/2 combinator" do
    defparsecp :optional_ascii, optional(ascii_char([?a..?z]))

    test "returns ok/error on empty" do
      assert optional_ascii("az") == {:ok, [?a], "z", %{}, {1, 0}, 1}
      assert optional_ascii("AZ") == {:ok, [], "AZ", %{}, {1, 0}, 0}
    end
  end

  describe "eventually/2 combinator" do
    hour = integer(min: 1, max: 2) |> label("hour")
    defparsecp :eventually_integer, eventually(hour)
    defparsecp :repeat_eventually, repeat(eventually(hour))

    defparsecp :eventually_complex,
               ascii_string([?a..?z], min: 1)
               |> integer(min: 1)
               |> eventually()

    hash_integer = string("#") |> integer(min: 1)
    defparsecp :eventually_partial, eventually(hash_integer)
    defparsecp :repeat_eventually_partial, repeat(eventually(hash_integer))

    defparsecp :choice_eventually_partial,
               choice([string("a") |> eventually(hash_integer), string("a##")])

    defparsecp :eventually_partial_newline, eventually(string("a\n") |> integer(min: 1))

    defparsecp :eventually_partial_context,
               eventually(post_traverse(string("#"), :count_attempt) |> integer(min: 1))

    defparsecp :eventually_error, eventually(post_traverse(integer(min: 1), :two_digits))

    defp two_digits(rest, [int], context, _line, _offset) when int < 100,
      do: {rest, [int], context}

    defp two_digits(_rest, _acc, _context, _line, _offset), do: {:error, "too large"}

    defp count_attempt(rest, acc, context, _line, _offset) do
      {rest, acc, Map.update(context, :attempts, 1, &(&1 + 1))}
    end

    test "returns ok/error" do
      assert eventually_integer("let's meet at 12?") == {:ok, [12], "?", %{}, {1, 0}, 16}

      assert eventually_integer("let's not meet") ==
               {:error, "expected hour", "", %{}, {1, 0}, 14}
    end

    test "returns ok/error with repeat" do
      assert repeat_eventually("let's meet at 12? or at 14!") ==
               {:ok, [12, 14], "!", %{}, {1, 0}, 26}

      assert repeat_eventually("let's not meet") == {:ok, [], "let's not meet", %{}, {1, 0}, 0}
    end

    test "returns ok/error with complex" do
      assert eventually_complex("ohno\nmatch13\n") == {:ok, ["match", 13], "\n", %{}, {2, 5}, 12}
    end

    test "retries from the next byte after a partial match" do
      assert eventually_partial("##42") == {:ok, ["#", 42], "", %{}, {1, 0}, 4}
      assert {:error, _, "", %{}, {1, 0}, 2} = eventually_partial("##")

      assert repeat_eventually_partial("##1 ##2 #") ==
               {:ok, ["#", 1, "#", 2], " #", %{}, {1, 0}, 7}

      assert choice_eventually_partial("a##1") == {:ok, ["a", "#", 1], "", %{}, {1, 0}, 4}
      assert choice_eventually_partial("a##") == {:ok, ["a##"], "", %{}, {1, 0}, 3}
    end

    test "retries from the next byte after a traversal error" do
      assert eventually_error("a123") == {:ok, [23], "", %{}, {1, 0}, 4}
    end

    test "restores position and context after a partial match" do
      assert eventually_partial_newline("a\na\n1") ==
               {:ok, ["a\n", 1], "", %{}, {3, 4}, 5}

      assert eventually_partial_context("# #1") ==
               {:ok, ["#", 1], "", %{attempts: 1}, {1, 0}, 4}
    end
  end

  describe "parsec/2 combinator" do
    defcombinatorp :parsec_inner,
                   choice([
                     map(ascii_char([?a..?z]), {:to_string, []}),
                     map(ascii_char([?A..?Z]), {:to_string, []})
                   ])

    defparsecp :parsec_string, string("T") |> parsec(:parsec_inner) |> string("O")
    defparsecp :parsec_repeat, repeat(parsec(:parsec_inner))
    defparsecp :parsec_map, map(parsec(:parsec_inner), {String, :to_integer, []})
    defparsecp :parsec_choice, choice([parsec(:parsec_inner), string("+")])
    defparsecp :parsec_repeat_map, repeat(map(parsec(:parsec_inner), {String, :to_integer, []}))

    test "returns ok/error with string" do
      assert parsec_string("TaO") == {:ok, ["T", "97", "O"], "", %{}, {1, 0}, 3}

      error = "expected string \"T\""
      assert parsec_string("ZaO") == {:error, error, "ZaO", %{}, {1, 0}, 0}

      error =
        "expected ASCII character in the range \"a\" to \"z\" or ASCII character in the range \"A\" to \"Z\""

      assert parsec_string("T1O") == {:error, error, "1O", %{}, {1, 0}, 1}

      error = "expected string \"O\""
      assert parsec_string("TaA") == {:error, error, "A", %{}, {1, 0}, 2}
    end

    test "returns ok/error with choice" do
      assert parsec_choice("+O") == {:ok, ["+"], "O", %{}, {1, 0}, 1}
      assert parsec_choice("O+") == {:ok, ["79"], "+", %{}, {1, 0}, 1}

      assert parsec_choice("==") ==
               {:error, "expected parsec_inner or string \"+\"", "==", %{}, {1, 0}, 0}
    end

    test "returns ok/error with repeat" do
      assert parsec_repeat("az") == {:ok, ["97", "122"], "", %{}, {1, 0}, 2}
      assert parsec_repeat("AZ") == {:ok, ["65", "90"], "", %{}, {1, 0}, 2}
      assert parsec_repeat("aAzZ") == {:ok, ["97", "65", "122", "90"], "", %{}, {1, 0}, 4}
      assert parsec_repeat("1aAzZ") == {:ok, [], "1aAzZ", %{}, {1, 0}, 0}
    end

    @error "expected ASCII character in the range \"a\" to \"z\" or ASCII character in the range \"A\" to \"Z\""

    test "returns ok/error with map" do
      assert parsec_map("az") == {:ok, [?a], "z", %{}, {1, 0}, 1}
      assert parsec_map("AZ") == {:ok, [?A], "Z", %{}, {1, 0}, 1}
      assert parsec_map("1aAzZ") == {:error, @error, "1aAzZ", %{}, {1, 0}, 0}
    end

    test "returns ok/error with repeat + map" do
      assert parsec_repeat_map("az") == {:ok, [?a, ?z], "", %{}, {1, 0}, 2}
      assert parsec_repeat_map("AZ") == {:ok, [?A, ?Z], "", %{}, {1, 0}, 2}
      assert parsec_repeat_map("1aAzZ") == {:ok, [], "1aAzZ", %{}, {1, 0}, 0}
    end
  end

  describe "parsec/1 with remote combinator" do
    defmodule Remote do
      defparsec :parsec_export,
                choice([
                  map(ascii_char([?a..?z]), {:to_string, []}),
                  map(ascii_char([?A..?Z]), {:to_string, []})
                ]),
                export_combinator: true

      defcombinator :parsec_remote,
                    choice([
                      map(ascii_char([?a..?z]), {:to_string, []}),
                      map(ascii_char([?A..?Z]), {:to_string, []})
                    ])
    end

    defparsecp :parsec_remote_repeat, repeat(parsec({Remote, :parsec_remote}))
    defparsecp :parsec_export_repeat, repeat(parsec({Remote, :parsec_export}))
    defparsecp :parsec_remote_ignore, string("a") |> ignore(parsec({Remote, :parsec_remote}))

    test "ignores only the remote combinator's tokens" do
      assert parsec_remote_ignore("abc") == {:ok, ["a"], "c", %{}, {1, 0}, 2}
    end

    test "returns ok/error with repeat" do
      assert parsec_remote_repeat("az") == {:ok, ["97", "122"], "", %{}, {1, 0}, 2}
      assert parsec_remote_repeat("AZ") == {:ok, ["65", "90"], "", %{}, {1, 0}, 2}
      assert parsec_remote_repeat("aAzZ") == {:ok, ["97", "65", "122", "90"], "", %{}, {1, 0}, 4}
      assert parsec_remote_repeat("1aAzZ") == {:ok, [], "1aAzZ", %{}, {1, 0}, 0}

      assert parsec_export_repeat("az") == {:ok, ["97", "122"], "", %{}, {1, 0}, 2}
      assert parsec_export_repeat("AZ") == {:ok, ["65", "90"], "", %{}, {1, 0}, 2}
      assert parsec_export_repeat("aAzZ") == {:ok, ["97", "65", "122", "90"], "", %{}, {1, 0}, 4}
      assert parsec_export_repeat("1aAzZ") == {:ok, [], "1aAzZ", %{}, {1, 0}, 0}
    end
  end

  describe "eos/1 combinator" do
    defparsecp :only_eos, eos()
    defparsecp :multi_eos, eos() |> eos()
    defparsecp :bad_eos, ascii_char([?a..?z]) |> eos() |> ascii_char([?a..?z])

    @error "expected end of string"

    test "returns ok/error" do
      assert only_eos("") == {:ok, [], "", %{}, {1, 0}, 0}
      assert only_eos("a") == {:error, @error, "a", %{}, {1, 0}, 0}
      assert multi_eos("") == {:ok, [], "", %{}, {1, 0}, 0}
    end

    test "never succeeds on bad eos" do
      assert bad_eos("a") ==
               {:error, "expected ASCII character in the range \"a\" to \"z\"", "", %{}, {1, 0},
                1}

      assert bad_eos("aa") ==
               {:error,
                "expected ASCII character in the range \"a\" to \"z\", followed by end of string",
                "aa", %{}, {1, 0}, 0}
    end
  end

  describe "bytes/2 combinator" do
    defparsec :parse_bytes, bytes(3)

    test "succeeds if input has sufficient bytes" do
      assert parse_bytes("abc") == {:ok, ["abc"], "", %{}, {1, 0}, 3}
    end

    test "fails if input has insufficient bytes" do
      assert parse_bytes("ab") == {:error, "expected 3 bytes", "ab", %{}, {1, 0}, 0}
    end
  end

  describe "generated guards" do
    test "spell codepoints out as literals" do
      assert guard_source(ascii_char([?a..?f])) =~ "x0 >= ?a and x0 <= ?f"
      assert guard_source(ascii_char([?\s, ?\n])) =~ "x0 === ?\\s or x0 === ?\\n"
      assert guard_source(ascii_char([?\t, ?\r])) =~ "x0 === ?\\t or x0 === ?\\r"
      assert guard_source(ascii_char([?\\, ?~])) =~ "x0 === ?\\\\ or x0 === ?~"
      assert guard_source(ascii_char(not: ?q)) =~ "x0 !== ?q"

      # Codepoints with no printable spelling stay as plain integers.
      assert guard_source(ascii_char([0x00, 0x1B])) =~ "x0 === 0 or x0 === 27"
      assert guard_source(utf8_char([?é, ?ą])) =~ "x0 === 233 or x0 === 261"
      assert guard_source(utf8_char([0x1F600, 0x1F601])) =~ "x0 === 128_512 or x0 === 128_513"
    end

    defp guard_source(combinator) do
      {defs, _inline} = NimbleParsec.Compiler.compile(:literals, combinator, [])

      Enum.map_join(defs, "\n", fn {_name, _args, guards, _body} -> Macro.to_string(guards) end)
    end
  end

  describe "continuing parser" do
    defparsecp :digits, [?0..?9] |> ascii_char() |> times(min: 1) |> label("digits")
    defparsecp :chars, [?a..?z] |> ascii_char() |> times(min: 1) |> label("chars")

    test "returns ok" do
      string = "123abc"
      assert {:ok, ~c"123", "abc" = rest, %{}, {1, 0} = line, byte_offset} = digits(string)

      assert chars(rest, line: line, byte_offset: byte_offset) ==
               {:ok, ~c"abc", "", %{}, {1, 0}, 6}
    end

    test "returns error" do
      string = "123:abc"
      assert {:ok, ~c"123", ":abc" = rest, %{}, {1, 0} = line, byte_offset} = digits(string)

      assert chars(rest, line: line, byte_offset: byte_offset) ==
               {:error, "expected chars", ":abc", %{}, {1, 0}, 3}
    end
  end

  defp location(rest, args, %{} = context, line, offset, tag) do
    {rest, [{tag, args, line, offset}], context}
  end

  defp bound?(document) do
    # A bound combinator merges with the prefix into one match, its error
    # clause and the final success clause. A loop alone can also have three.
    {defs, _} = NimbleParsec.Compiler.compile(:not_used, concat(string("prefix"), document), [])
    length(defs) == 3
  end

  defp not_bound?(document), do: not bound?(document)

  def error_when_last_is_z(rest, acc, %{} = context, {line, line_offset}, byte_offset)
      when is_binary(rest) and is_integer(line) and is_integer(line_offset) and
             is_integer(byte_offset) do
    case acc do
      [?z | _] -> {:error, "last is z"}
      acc -> {rest, acc, context}
    end
  end

  def error_when_next_is_0(rest, %{} = context, {line, line_offset}, byte_offset)
      when is_integer(line) and is_integer(line_offset) and is_integer(byte_offset) do
    case rest do
      <<?0, _::binary>> -> {:error, "next is 0"}
      _ -> {rest, [], context}
    end
  end

  def from_code_to_code(rest, _tokens, %{} = context, {line, line_offset}, byte_offset)
      when is_binary(rest) and is_integer(line) and is_integer(line_offset) and
             is_integer(byte_offset) do
    <<code, rest::binary>> = rest

    case :binary.split(rest, <<code>>) do
      [prefix, rest] -> {rest, [{<<code>>, prefix}], context}
      [_] -> {:error, "missing closing #{<<code>>}"}
    end
  end

  def public_join_and_wrap(rest, args, %{} = context, {line, line_offset}, byte_offset, joiner)
      when is_binary(rest) and is_integer(line) and is_integer(line_offset) and
             is_integer(byte_offset) do
    {rest, args |> Enum.join(joiner) |> List.wrap(), context}
  end

  defp private_join_and_wrap(rest, args, %{} = context, {line, line_offset}, byte_offset, joiner)
       when is_binary(rest) and is_integer(line) and is_integer(line_offset) and
              is_integer(byte_offset) do
    {rest, args |> Enum.join(joiner) |> List.wrap(), context}
  end
end
