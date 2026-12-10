defmodule PanicTest do
  use ExUnit.Case

  test "panics in NIFs are caught" do
    assert_raise ErlangError, &RustlerTest.panic_in_nif/0
    assert_raise ErlangError, &RustlerTest.panic_in_encode/0

    assert_raise ErlangError, fn ->
      RustlerTest.panic_in_decode(:anything)
    end
  end

  test "panics in error encoding, return drops, and panic payload drops are caught" do
    assert_raise ErlangError, "Erlang error: :nif_panicked", &RustlerTest.panic_in_error_atom/0

    assert_raise ErlangError,
                 "Erlang error: :nif_panicked",
                 &RustlerTest.panic_in_error_raise_atom/0

    assert_raise ErlangError,
                 "Erlang error: :nif_panicked",
                 &RustlerTest.panic_in_error_term_encode/0

    assert_raise ErlangError,
                 "Erlang error: :nif_panicked",
                 &RustlerTest.panic_in_error_raise_term_encode/0

    assert_raise ErlangError, "Erlang error: :nif_panicked", &RustlerTest.panic_in_return_drop/0

    assert_raise ErlangError,
                 "Erlang error: :nif_panicked",
                 &RustlerTest.panic_in_error_term_drop/0

    assert_raise ErlangError, "Erlang error: :nif_panicked", &RustlerTest.panic_in_payload_drop/0

    assert_raise ErlangError,
                 "Erlang error: :nif_panicked",
                 &RustlerTest.panic_in_encode_and_drop/0

    assert_raise ErlangError,
                 "Erlang error: :nif_panicked",
                 &RustlerTest.panic_in_error_term_encode_and_drop/0
  end
end
