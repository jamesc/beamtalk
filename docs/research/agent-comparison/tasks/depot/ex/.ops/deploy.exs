# Loads the modules that changed into the running node. The processes of a changed module are suspended
# meanwhile. When its @vsn differs from the one their state was made with, code_change(old_vsn, state, [])
# is called, once. If that fails, the process stays suspended with its old state, and the next deploy tries again.
ebin = Path.expand("_build/dev/lib/depot/ebin")

changed =
  for beam <- Path.wildcard(ebin <> "/*.beam"),
      mod = beam |> Path.basename(".beam") |> String.to_atom(),
      {:ok, {_, md5}} = :beam_lib.md5(String.to_charlist(beam)),
      not (Code.ensure_loaded?(mod) and mod.module_info(:md5) == md5),
      do: mod

vsn = fn mod -> mod.module_info(:attributes)[:vsn] |> List.wrap() |> List.first() end

# {module, process, the version of its state}
servers =
  for {_, pid, :worker, [mod]} <- Supervisor.which_children(Depot.Supervisor), is_pid(pid) do
    {mod, pid, :persistent_term.get({:depot_state, pid}, vsn.(mod))}
  end

for {mod, pid, _} <- servers, mod in changed, do: :sys.suspend(pid)

for mod <- changed do
  :code.purge(mod)
  {:module, _} = :code.load_file(mod)
end

for {mod, pid, old} <- servers, mod in changed or vsn.(mod) != old do
  result = if vsn.(mod) == old, do: :ok, else: :sys.change_code(pid, mod, old, [])

  if result == :ok do
    :persistent_term.put({:depot_state, pid}, vsn.(mod))
    :sys.resume(pid)
  else
    :persistent_term.put({:depot_state, pid}, old)
    IO.puts("#{inspect(mod)} stays suspended, code_change failed: #{inspect(result)}")
  end
end

IO.puts("Reloaded: " <> Enum.map_join(changed, ", ", &inspect/1))
