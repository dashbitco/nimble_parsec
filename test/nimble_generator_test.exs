defmodule NimbleGeneratorTest do
  use ExUnit.Case, async: true

  import NimbleParsec

  describe "ascii_char" do
    test "unbound" do
      for _ <- 1..10 do
        assert <<_>> = ascii_char([]) |> generate()
      end
    end

    test "inclusive range" do
      for _ <- 1..10 do
        assert <<x>> = ascii_char([?0..?9]) |> generate()
        assert x in ?0..?9
      end
    end

    test "inclusive chars" do
      for _ <- 1..10 do
        assert <<x>> = ascii_char(Enum.to_list(?0..?9)) |> generate()
        assert x in ?0..?9
      end
    end

    test "exclusive range" do
      for _ <- 1..10 do
        assert "0" = ascii_char([?0..?9, not: ?1..?9]) |> generate()
      end
    end

    test "exclusive chars" do
      for _ <- 1..10 do
        assert "0" = ascii_char([?0..?9] ++ Enum.map(?1..?9, &{:not, &1})) |> generate()
      end
    end
  end

  describe "exclusive ranges covering the candidate pool" do
    test "utf8_char generates codepoints above the excluded pool" do
      for _ <- 1..10 do
        assert <<codepoint::utf8>> = utf8_char(not: 0..255) |> generate()
        assert codepoint > 255
      end
    end

    test "utf8_string generates codepoints above the excluded pool" do
      assert <<first::utf8, second::utf8>> = utf8_string([not: 0..255], 2) |> generate()

      assert first > 255
      assert second > 255
    end

    test "ascii_char raises when every codepoint is excluded" do
      assert_raise ArgumentError, ~r/cannot generate a codepoint/, fn ->
        ascii_char(not: 0..255) |> generate()
      end

      assert_raise ArgumentError, ~r/cannot generate a codepoint/, fn ->
        ascii_char([?a, not: ?a]) |> generate()
      end
    end

    test "ascii_string raises when every codepoint is excluded" do
      assert_raise ArgumentError, ~r/cannot generate a codepoint/, fn ->
        ascii_string([not: 0..255], 2) |> generate()
      end
    end
  end

  test "utf_char" do
    assert eventually?(fn -> utf8_char([?á, ?é]) |> generate() == "á" end)
    assert eventually?(fn -> utf8_char([?á, ?é]) |> generate() == "é" end)
  end

  test "string" do
    assert string("foo") |> generate() == "foo"
  end

  test "concat" do
    assert string("foo") |> string("bar") |> generate() == "foobar"
  end

  test "eos" do
    assert string("foo") |> string("bar") |> eos() |> generate() == "foobar"
  end

  test "label" do
    assert string("foo") |> label("foo") |> string("bar") |> generate() == "foobar"
  end

  test "traverse" do
    assert string("foo") |> pre_traverse({:fun, []}) |> string("bar") |> generate() == "foobar"
  end

  test "choice" do
    parsec = choice([string("foo"), string("bar")])
    assert eventually?(fn -> generate(parsec) == "foo" end)
    assert eventually?(fn -> generate(parsec) == "bar" end)

    assert choice(empty(), [string("foo"), string("bar")], gen_weights: [0, 1]) |> generate() ==
             "bar"

    assert choice(empty(), [string("foo"), string("bar")], gen_weights: [1, 0]) |> generate() ==
             "foo"
  end

  test "positive lookahead" do
    assert lookahead(string("foo")) |> string("foo") |> generate() == "foo"
  end

  test "negative lookahead" do
    assert lookahead_not(string("foo")) |> string("bar") |> generate() == "bar"
  end

  test "eventually" do
    assert eventually(string("foo")) |> generate() == "foo"

    assert string("a")
           |> eventually(string("foo") |> string("bar"))
           |> string("b")
           |> generate() == "afoobarb"
  end

  test "repeat" do
    parsec = repeat(string("foo"))
    assert eventually?(fn -> generate(parsec) == "" end)
    assert eventually?(fn -> generate(parsec) == "foo" end)
    assert eventually?(fn -> generate(parsec) == "foofoo" end)

    parsec = repeat(empty(), string("foo"), gen_times: 2..3)
    assert eventually?(fn -> generate(parsec) == "foofoo" end)
    assert eventually?(fn -> generate(parsec) == "foofoofoo" end)

    assert repeat(empty(), string("foo"), gen_times: 1) |> generate() == "foo"
  end

  test "times" do
    parsec = times(string("foo"), min: 2, max: 3)
    assert eventually?(fn -> generate(parsec) == "foofoo" end)
    assert eventually?(fn -> generate(parsec) == "foofoofoo" end)

    parsec = times(string("foo"), min: 2, gen_times: 2..3)
    assert eventually?(fn -> generate(parsec) == "foofoofoofoo" end)
    assert eventually?(fn -> generate(parsec) == "foofoofoofoofoo" end)

    assert times(string("foo"), min: 2, gen_times: 3) |> generate() == "foofoofoofoofoo"
  end

  test "bytes" do
    parsec = bytes(3)
    assert byte_size(generate(parsec)) === 3
  end

  test "ascii_string" do
    assert ascii_string([?a..?z], 3) |> generate() =~ ~r/\A[a-z]{3}\z/

    parsec = ascii_string([?a..?z], min: 2)
    assert eventually?(fn -> generate(parsec) =~ ~r/\A[a-z]{2}\z/ end)
    assert eventually?(fn -> generate(parsec) =~ ~r/\A[a-z]{5}\z/ end)

    parsec = ascii_string([?a..?z], min: 2, max: 3)
    assert eventually?(fn -> generate(parsec) =~ ~r/\A[a-z]{2}\z/ end)
    assert eventually?(fn -> generate(parsec) =~ ~r/\A[a-z]{3}\z/ end)
  end

  test "utf8_string" do
    parsec = utf8_string([?á..?é], min: 1, max: 2)
    assert eventually?(fn -> generate(parsec) =~ ~r/\A[á-é]{1}\z/u end)
    assert eventually?(fn -> generate(parsec) =~ ~r/\A[á-é]{2}\z/u end)
  end

  defparsec :string_foo, string("foo"), export_metadata: true
  defparsec :string_choice, choice([parsec(:string_foo), string("bar")]), export_metadata: true

  describe "error conditions" do
    test "parsec" do
      assert_raise RuntimeError, ~r"use a remote parsec instead", fn ->
        parsec(:foo) |> generate()
      end

      assert eventually?(fn -> generate(parsec({__MODULE__, :string_choice})) == "foo" end)
      assert eventually?(fn -> generate(parsec({__MODULE__, :string_choice})) == "bar" end)
    end

    test "eos too early" do
      assert_raise ArgumentError, ~r"found :eos not at the end of parsecs", fn ->
        eos() |> string("foo") |> generate()
      end
    end

    test "unavailable module" do
      assert_raise RuntimeError,
                   "cannot handle parsec({NoSuchModuleSurely, :parse}) because NoSuchModuleSurely is not available",
                   fn ->
                     parsec({NoSuchModuleSurely, :parse}) |> generate()
                   end
    end

    @error "cannot handle parsec({NimbleGeneratorTest, :no_metadata}) because NimbleGeneratorTest did not set :export_metadata when defining no_metadata"
    test "module did not set :export_metadata" do
      assert_raise RuntimeError, @error, fn ->
        parsec({__MODULE__, :no_metadata}) |> generate()
      end
    end

    def no_metadata, do: nil
  end

  defp eventually?(fun) do
    Enum.any?(1..100, fn _ -> fun.() end)
  end
end
