defmodule BtAttachWeb.Layouts do
  @moduledoc """
  The "root" layout: the page around every screen, set by the router.
  """
  use BtAttachWeb, :html

  embed_templates "layouts/*"
end
