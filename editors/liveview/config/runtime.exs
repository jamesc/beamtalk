import Config

# config/runtime.exs is executed for all environments, including
# during releases. It is executed after compilation and before the
# system starts, so it is typically used to load production configuration
# and secrets from environment variables or elsewhere. Do not define
# any compile-time configuration in here, as it won't be applied.
# The block below contains prod specific runtime configuration.

# ## Using releases
#
# If you use `mix release`, you need to explicitly enable the server
# by passing the PHX_SERVER=true when you start it:
#
#     PHX_SERVER=true bin/bt_attach start
#
# Alternatively, you can use `mix phx.gen.release` to generate a `bin/server`
# script that automatically sets the env var above.
if System.get_env("PHX_SERVER") do
  config :bt_attach, BtAttachWeb.Endpoint, server: true
end

# Resolve the IDE's OIDC configuration once at boot (ADR 0091 Decision 1).
#
# Read from ~/.beamtalk/ide.toml (or $BT_IDE_CONFIG) with per-key env overrides;
# fail closed (raise, stopping boot) on an incomplete/invalid config rather than
# serving an RCE-bearing tool with broken auth. When OIDC is not requested (no
# file, no BT_OIDC_* env) this resolves to `nil` and the front runs
# unauthenticated — the unchanged zero-config localhost story (ADR 0020). Tests
# set `config :bt_attach, :oidc, ...` directly and are unaffected by this block.
oidc =
  if config_env() == :test do
    nil
  else
    oidc = BtAttach.IdeConfig.load!()
    # Fail closed at boot if OIDC is enabled without a role map (ADR 0091
    # Decision 4): RBAC must never default to a privileged or silent fallback.
    if oidc, do: BtAttach.Rbac.validate!(oidc)
    config :bt_attach, :oidc, oidc
    # The coding agent (ADR 0169 Decision 2): off unless ide.toml or BT_IDE_AGENT
    # asks for it, and never with OIDC (`BtAttach.Agent.status/0`).
    config :bt_attach, :agent, BtAttach.IdeConfig.agent()
    config :bt_attach, :agent_turn_minutes, BtAttach.IdeConfig.agent_turn_minutes()
    config :bt_attach, :agent_deny_read, BtAttach.IdeConfig.agent_deny_read()
    config :bt_attach, :agent_model, BtAttach.IdeConfig.agent_model()
    config :bt_attach, :agent_effort, BtAttach.IdeConfig.agent_effort()
    oidc
  end

if config_env() == :prod do
  # The secret key base is used to sign/encrypt cookies and other secrets.
  # A default value is used in config/dev.exs and config/test.exs but you
  # want to use a different value for prod and you most likely don't want
  # to check this value into version control, so we use an environment
  # variable instead.
  secret_key_base =
    System.get_env("SECRET_KEY_BASE") ||
      raise """
      environment variable SECRET_KEY_BASE is missing.
      You can generate one by calling: mix phx.gen.secret
      """

  # PORT=0 is valid: the desktop broker passes it so the OS picks a free port
  # inside the listener's own bind, and reads the bound port back from
  # BT_ATTACH_PORT_FILE (BtAttach.PortReport, BT-4398). Generated absolute
  # URLs then carry port 0; nothing on that local lane builds them.
  port = String.to_integer(System.get_env("PORT") || "4000")

  # The advertised URL (boot banner + generated absolute URLs) must match how
  # the IDE is actually reached. An unset or empty PHX_HOST is the zero-config
  # local-trial mode `bin/server` documents — advertise http://localhost:<port>,
  # which is what `http:` binds below. A non-empty PHX_HOST means a real
  # deployment terminating TLS in front of us, so advertise https://<host>:443.
  {url_scheme, url_host, url_port} =
    case System.get_env("PHX_HOST") do
      host when is_binary(host) and host != "" -> {"https", host, 443}
      _ -> {"http", "localhost", port}
    end

  # Session (and OIDC handshake) cookies are `Secure` exactly when the IDE is
  # reached over TLS — i.e. the same PHX_HOST posture that picked `url_scheme`
  # above. The desktop/local-trial mode (PHX_HOST unset) serves plain
  # http://localhost, where WKWebView (Tauri) silently drops Secure cookies —
  # no localhost exception like Chrome/Firefox — leaving every LiveView join
  # session-less ("stale" refusal → full-page reload → infinite reload loop,
  # BT-3233). Read at runtime by BtAttachWeb.Endpoint.session_options/0 and
  # BtAttachWeb.OidcHandshake.
  config :bt_attach, :secure_session, url_scheme == "https"

  config :bt_attach, :dns_cluster_query, System.get_env("DNS_CLUSTER_QUERY")

  # Bind address (ADR 0097 Implementation §1b, BT-5065). Unset/empty binds
  # loopback only: with no auth gate the front trusts every request as Owner and
  # exposes eval, so it must not be network-reachable by accident (ADR 0020
  # principle 1). A remote deploy sets BT_ATTACH_BIND_IP (e.g. `::` or
  # `0.0.0.0`) *and* configures OIDC. A non-loopback bind with no gate (no OIDC,
  # no BT_IDE_DEV_AUTH) refuses to boot unless BT_IDE_ALLOW_UNAUTHENTICATED=1,
  # which BtAttach.Application logs as a warning every boot. An unparseable
  # value fails closed (raise) rather than silently falling back.
  bind_ip =
    case System.get_env("BT_ATTACH_BIND_IP") do
      unset when unset in [nil, ""] ->
        BtAttach.BindPolicy.default_ip()

      addr ->
        case :inet.parse_address(String.to_charlist(addr)) do
          {:ok, parsed} ->
            parsed

          {:error, _reason} ->
            raise "invalid BT_ATTACH_BIND_IP: #{inspect(addr)} is not a valid IP address"
        end
    end

  dev_auth? = String.downcase(System.get_env("BT_IDE_DEV_AUTH", "")) in ~w(1 true yes)

  allow_unauth? =
    BtAttach.BindPolicy.allow_unauthenticated?(System.get_env("BT_IDE_ALLOW_UNAUTHENTICATED"))

  case BtAttach.BindPolicy.check!(bind_ip, oidc != nil or dev_auth?, allow_unauth?) do
    :unauthenticated_opt_in -> config :bt_attach, :unauthenticated_remote_bind, bind_ip
    :ok -> :ok
  end

  config :bt_attach, BtAttachWeb.Endpoint,
    url: [host: url_host, port: url_port, scheme: url_scheme],
    http: [
      # Loopback by default; see BT_ATTACH_BIND_IP above for remote deploys.
      # See the documentation on https://hexdocs.pm/bandit/Bandit.html#t:options/0
      # for details about using IPv6 vs IPv4 and loopback vs public addresses.
      ip: bind_ip,
      port: port
    ],
    secret_key_base: secret_key_base

  # ## SSL Support
  #
  # To get SSL working, you will need to add the `https` key
  # to your endpoint configuration:
  #
  #     config :bt_attach, BtAttachWeb.Endpoint,
  #       https: [
  #         ...,
  #         port: 443,
  #         cipher_suite: :strong,
  #         keyfile: System.get_env("SOME_APP_SSL_KEY_PATH"),
  #         certfile: System.get_env("SOME_APP_SSL_CERT_PATH")
  #       ]
  #
  # The `cipher_suite` is set to `:strong` to support only the
  # latest and more secure SSL ciphers. This means old browsers
  # and clients may not be supported. You can set it to
  # `:compatible` for wider support.
  #
  # `:keyfile` and `:certfile` expect an absolute path to the key
  # and cert in disk or a relative path inside priv, for example
  # "priv/ssl/server.key". For all supported SSL configuration
  # options, see https://hexdocs.pm/plug/Plug.SSL.html#configure/1
  #
  # We also recommend setting `force_ssl` in your config/prod.exs,
  # ensuring no data is ever sent via http, always redirecting to https:
  #
  #     config :bt_attach, BtAttachWeb.Endpoint,
  #       force_ssl: [hsts: true]
  #
  # Check `Plug.SSL` for all available options in `force_ssl`.
end
