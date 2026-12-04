defmodule Melbyd.Color do
  @moduledoc """
  Color parsing.
  """

  def parse(color_str) do
    {r, g, b, _a} = Melbyd.Nifs.parse_color(color_str)
    {r, g, b}
  end
end
