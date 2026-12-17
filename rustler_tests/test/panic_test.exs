defmodule PanicTest do
  use ExUnit.Case

  test "a panic while dropping a return value raises :nif_panicked" do
    assert catch_error(RustlerTest.panic_in_return_drop()) == :nif_panicked
    assert catch_error(RustlerTest.panic_in_error_term_drop()) == :nif_panicked
    assert catch_error(RustlerTest.panic_in_encode_and_drop()) == :nif_panicked
  end

  test "a panic while dropping a panic payload raises :nif_panicked" do
    assert catch_error(RustlerTest.panic_in_payload_drop()) == :nif_panicked
  end

  test "panics in NIFs are caught" do
    assert_raise ErlangError, &RustlerTest.panic_in_nif/0
    assert_raise ErlangError, &RustlerTest.panic_in_encode/0

    assert_raise ErlangError, fn ->
      RustlerTest.panic_in_decode(:anything)
    end
  end

  test "an invalid error atom raises :nif_panicked" do
    assert catch_error(RustlerTest.panic_in_error_atom()) == :nif_panicked
    assert catch_error(RustlerTest.panic_in_error_raise_atom()) == :nif_panicked
  end

  test "a panic while encoding an error term raises :nif_panicked" do
    assert catch_error(RustlerTest.panic_in_error_term_encode()) == :nif_panicked
    assert catch_error(RustlerTest.panic_in_error_raise_term_encode()) == :nif_panicked
  end
end
