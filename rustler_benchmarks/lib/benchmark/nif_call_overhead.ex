defmodule Benchmark.NifCallOverhead.Unrolled do
  @moduledoc false

  defmacro loop(name, {:&, _, [{:/, _, [{{:., _, [module, fun]}, _, []}, arity]}]}) do
    args = Macro.generate_arguments(arity, __MODULE__)
    call = quote do: unquote(module).unquote(fun)(unquote_splicing(args))

    quote do
      defp unquote(name)(unquote_splicing(args)) do
        unquote_splicing(List.duplicate(call, 1_000))
        :ok
      end
    end
  end
end

defmodule Benchmark.NifCallOverhead do
  @moduledoc """
  Benchmark the fixed per-call cost of NIFs. Measured functions are called many
  times in an unrolled loop to get around issues of clock resolution. Reported
  times are for a fixed number of calls.
  """

  require Benchmark.NifCallOverhead.Unrolled
  alias Benchmark.NifCallOverhead.Unrolled

  def run do
    res = Benchmark.make_resource()
    manual_res = Benchmark.make_manual_resource()

    # Sanity checks
    {} = Benchmark.noop_3(1, 2, 3)
    {} = Benchmark.noop_resource(res)
    {} = Benchmark.noop_manual_resource(manual_res)

    # Benchmark
    Benchee.run(%{
      "elixir_noop_3" => fn -> elixir_noop_3(1, 2, 3) end,
      "void" => fn -> void() end,
      "noop_3" => fn -> noop_3(1, 2, 3) end,
      "noop_resource" => fn -> noop_resource(res) end,
      "noop_manual_resource" => fn -> noop_manual_resource(manual_res) end
    })
  end

  def noop(_, _, _), do: :ok

  Unrolled.loop(:elixir_noop_3, &__MODULE__.noop/3)
  Unrolled.loop(:void, &Benchmark.void/0)
  Unrolled.loop(:noop_3, &Benchmark.noop_3/3)
  Unrolled.loop(:noop_resource, &Benchmark.noop_resource/1)
  Unrolled.loop(:noop_manual_resource, &Benchmark.noop_manual_resource/1)
end
