local shell_ui_command = "hypr_shell_ui"
local columns_layout = "nStack"
local large_main_layout = "master"
local grid_layout = "grid"
local quadrants_layout = "quadrants"
local monocle_layout = "monocle"

local runtime_dir = os.getenv("XDG_RUNTIME_DIR")
local instance = os.getenv("HYPRLAND_INSTANCE_SIGNATURE")
local tabs_state_path = runtime_dir and instance and (runtime_dir .. "/hyprland-tabs-" .. instance) or nil

return {
  main_mod = "SUPER",
  mod_alt = "SUPER + ALT",
  hyper = "SUPER + CTRL + ALT",

  terminal = "ghostty --gtk-single-instance=false",
  shell_ui_command = shell_ui_command,
  launcher_command = shell_ui_command .. " launcher",
  run_menu = shell_ui_command .. " run",

  -- Hyprland shadows ordinary keybinds after one fires; without transparent,
  -- the first overview chord after a focus-moving bind can be skipped.
  overview_bind_opts = { dont_inhibit = true, transparent = true },
  overview_trace_enabled_path = "/tmp/hypr-overview-bind.enable",
  overview_trace_path = "/tmp/hypr-overview-bind.log",
  notification_icons = {
    warning = 0,
    info = 1,
    hint = 2,
    error = 3,
    confused = 4,
    ok = 5,
    none = 6,
  },

  max_workspace = 9,
  columns_layout = columns_layout,
  large_main_layout = large_main_layout,
  grid_layout = grid_layout,
  quadrants_layout = quadrants_layout,
  monocle_layout = monocle_layout,
  layout_cycle = { columns_layout, large_main_layout, quadrants_layout, grid_layout },
  layout_names = {
    [columns_layout] = "Columns",
    [large_main_layout] = "Large main",
    [quadrants_layout] = "Quadrants",
    [grid_layout] = "Grid",
    [monocle_layout] = "Monocle",
  },
  inactive_opacity_override_tag = "no-inactive-opacity",
  gaming_window_tag = "gaming",
  gaming_window_disabled_tag = "no-gaming",
  gaming_window_class_patterns = {},
  gaming_window_title_patterns = {},
  gaming_window_excluded_class_patterns = {
    "^[Hh]eroic$",
    "^[Ss]team$",
  },
  gaming_window_excluded_title_patterns = {
    "^Heroic Games Launcher$",
    "^Steam$",
  },
  current_layout = columns_layout,
  enable_nstack = true,
  -- Disabled 2026-06-11: live-preview backend SEGVs Hyprland (shouldRenderWindow
  -- hook fires on every popup commit). Re-enable once fixed upstream.
  enable_hyprexpo = false,
  enable_hyprwinview = true,
  enable_hyprtasking = true,
  enable_workspace_history = true,
  -- Disabled 2026-06-28: causes the cursor to intermittently disappear
  -- (confirmed by unloading the plugin live — cursor stopped vanishing).
  -- It replaces cursor rendering via lockSoftwareAll for its tilt/shake
  -- effects. Re-enable only after verifying upstream fixed this.
  enable_dynamic_cursors = false,
  enable_hyprglass = false,
  hyprland_gaps_enabled = os.getenv("IMALISON_HYPRLAND_GAPS") ~= "0",
  hyprland_cursor_size = tonumber(os.getenv("IMALISON_HYPRLAND_CURSOR_SIZE")) or 24,
  hypr_visual_performance_mode = false,
  configure_nstack_plugin_from_lua = false,
  workspace_layouts = {},
  tabbed_workspaces = {},
  tabbed_focus_policy = nil,
  tabbed_sync_pending = false,
  tabs_state_path = tabs_state_path,
  saved_tabs = nil,
  quadrants_arranging = false,
  window_picker_mode = nil,
  window_picker_candidates = {},
  stack_update_pending = false,
  monocle_notice = nil,
}
