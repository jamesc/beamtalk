# This file is responsible for configuring your application
# and its dependencies with the aid of the Config module.
#
# This configuration file is loaded before any dependency and
# is restricted to this project.

# General application configuration
import Config

config :bt_attach,
  generators: [timestamp_type: :utc_datetime]

# Configures the endpoint
config :bt_attach, BtAttachWeb.Endpoint,
  url: [host: "localhost"],
  adapter: Bandit.PhoenixAdapter,
  render_errors: [
    formats: [html: BtAttachWeb.ErrorHTML, json: BtAttachWeb.ErrorJSON],
    layout: false
  ],
  pubsub_server: BtAttach.PubSub,
  live_view: [signing_salt: "LL6kIKA9"]

# Configure esbuild (the version is required)
config :esbuild,
  version: "0.21.5",
  bt_attach: [
    # CodeMirror (BT-2538) resolves from assets/node_modules; the phoenix_* JS
    # still resolves from the hex deps dir via NODE_PATH, version-locked to the
    # hex packages.
    #
    # css/next.css is the stylesheet of `/next` (ADR 0169), which shares none of
    # app.css. `--entry-names=[name]` keeps both outputs flat in assets/.
    args:
      ~w(js/app.js css/next.css --entry-names=[name] --bundle --target=es2017 --outdir=../priv/static/assets --external:/fonts/* --external:/images/*),
    cd: Path.expand("../assets", __DIR__),
    env: %{"NODE_PATH" => Path.expand("../deps", __DIR__)}
  ]

# Configure tailwind (the version is required)
config :tailwind,
  version: "3.4.3",
  bt_attach: [
    args: ~w(
      --config=tailwind.config.js
      --input=css/app.css
      --output=../priv/static/assets/app.css
    ),
    cd: Path.expand("../assets", __DIR__)
  ]

# Configures Elixir's Logger
config :logger, :console,
  format: "$time $metadata[$level] $message\n",
  metadata: [:request_id]

# Use Jason for JSON parsing in Phoenix
config :phoenix, :json_library, Jason

# Import environment specific config. This must remain at the bottom
# of this file so it overrides the configuration defined above.
import_config "#{config_env()}.exs"
