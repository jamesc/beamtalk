# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

# Data and behaviour paired with the Beamtalk fixtures in ../beamtalk/src.

defmodule VeBench.Point do
  defstruct x: 0, y: 0

  def x(%__MODULE__{x: x}), do: x

  def sum(%__MODULE__{x: x, y: y}), do: x + y
end

defmodule VeBench.Square do
  defstruct side: 3

  def area(%__MODULE__{side: s}), do: s * s
end

defprotocol VeBench.Area do
  def area(shape)
end

defimpl VeBench.Area, for: VeBench.Square do
  def area(%VeBench.Square{side: s}), do: s * s
end

# A second implementation, so the consolidated protocol has more than one
# clause to choose from (as a real protocol would).
defimpl VeBench.Area, for: VeBench.Point do
  def area(%VeBench.Point{x: x, y: y}), do: x * y
end

defmodule VeBench.Base do
  defstruct v: 1

  def base(%{v: v}), do: v
end

# "Subclass": the inherited method is a delegate to the base module.
defmodule VeBench.Sub do
  defstruct v: 1

  defdelegate base(s), to: VeBench.Base

  def via_self(s), do: base(s)
end

# Rows 5d and 5e: `super` in Elixir reaches the definition that `use` injected
# into the same module, so it compiles to a local call.
defmodule VeBench.Overridable do
  defmacro __using__(_) do
    quote do
      def base(s), do: s.v
      def double(x), do: x * 2
      defoverridable base: 1, double: 1
    end
  end
end

defmodule VeBench.SuperSub do
  defstruct v: 1
  use VeBench.Overridable

  def base(s), do: super(s)
end

defmodule VeBench.SuperMath do
  use VeBench.Overridable

  def double(x), do: super(x)
end

defmodule VeBench.Math do
  def double(x), do: x * 2

  # Named constants (rows 3k-3m).
  def protocol_error, do: 1
  def name, do: "protocol error"
  def tag, do: :protocol_error
end

defmodule VeBench.Helpers do
  def ok(x), do: {:ok, x}
end

defmodule VeBench.Counter do
  use GenServer

  def start, do: GenServer.start(__MODULE__, 0)
  def start_link(n), do: GenServer.start_link(__MODULE__, n)

  @impl true
  def init(n), do: {:ok, n}

  @impl true
  def handle_call(:count, _from, n), do: {:reply, n, n}
  def handle_call(:increment, _from, n), do: {:reply, n + 1, n + 1}
  def handle_call(:probe, _from, n), do: {:reply, is_integer(n), n}
  def handle_call(:via_self, _from, n), do: {:reply, increment(n), increment(n)}
  def handle_call({:sum_of, %VeBench.Point{x: x, y: y}}, _from, n), do: {:reply, x + y, n}

  # Row 11l (BT-5207): the loop threads a state map and writes it each pass,
  # like the actor's StateAcc loop.
  def handle_call({:spin, k}, _from, _n), do: spun(spin(%{count: k}))

  defp spun(%{count: n}), do: {:reply, n, n}

  defp spin(%{count: k} = s) when 0 < k, do: spin(Map.put(s, :count, k - 1))
  defp spin(s), do: s

  defp increment(n), do: n + 1

  @impl true
  def handle_cast(:increment, n), do: {:noreply, n + 1}
end

# Rows 16a, 16b and 16d: the GenServer twin of VbRunner (beamtalk/src/vb_runner.bt).
# init/1 asks for a continue step, as `initialize` asks for `continueWith: #run`,
# and the step stops the server, as `run` sends `stopWith: #normal`.
defmodule VeBench.Runner do
  use GenServer

  @impl true
  def init(_), do: {:ok, nil, {:continue, :run}}

  @impl true
  def handle_continue(:run, s), do: {:stop, :normal, s}
end

# Row 7e (BT-4280): the inherited twin of 7f, a GenServer whose call handler
# is delegated to VeBench.Counter's.
defmodule VeBench.SubCounter do
  use GenServer

  def start, do: GenServer.start(__MODULE__, 0)

  @impl true
  def init(n), do: {:ok, n}

  @impl true
  defdelegate handle_call(msg, from, n), to: VeBench.Counter
end
