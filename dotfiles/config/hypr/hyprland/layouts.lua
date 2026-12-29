local M = {}

function M.setup(ctx)
  local _ENV = ctx
  local configure_quadrants_master
  local focus_workspace
  local move_window_to_workspace
  local is_tabbed_workspace
  local focus_tab
  local move_tab

  local function is_nstack_layout(layout)
    return layout == columns_layout or layout == grid_layout
  end

  local function hyprland_layout(layout)
    if layout == quadrants_layout then
      return large_main_layout
    elseif layout == grid_layout then
      return columns_layout
    end
    return layout
  end

  configure_quadrants_master = function()
    if quadrants_arranging or current_layout ~= quadrants_layout then
      return
    end

    local workspace = active_workspace()
    if not is_normal_workspace(workspace) then
      return
    end

    local windows = tiled_windows(workspace)
    if #windows == 0 then
      return
    end

    sort_windows_by_visual_position(windows)

    local focused = hl.get_active_window()
    quadrants_arranging = true
    dispatch(hl.dsp.focus({ window = window_selector(windows[1]) }))
    dispatch(hl.dsp.layout("orientationleft"))
    dispatch(hl.dsp.layout("mfact exact 0.5"))

    for _ = 1, #windows do
      dispatch(hl.dsp.layout("removemaster"))
    end

    if #windows >= 3 then
      dispatch(hl.dsp.layout("addmaster"))
    end

    quadrants_arranging = false
    focus_workspace(workspace.id)
    if focused and same_workspace(focused.workspace, workspace) then
      dispatch(hl.dsp.focus({ window = window_selector(focused) }))
    end
  end

  local function update_nstack_count()
    if current_layout == quadrants_layout then
      -- Arranging focuses each window, which would switch tabs.
      if not is_tabbed_workspace(active_workspace()) then
        configure_quadrants_master()
      end
      return
    end

    if not enable_nstack or not is_nstack_layout(current_layout) then
      return
    end

    local workspace = hl.get_active_workspace()
    local count = tiled_window_count(workspace)
    if count == 0 then
      return
    end

    if current_layout == columns_layout and nstack_supports_auto_stacks() then
      -- The plugin sizes stacks to the window count on every recalculation,
      -- which also covers paths that fire no window events (e.g. float -> tile).
      dispatch(hl.dsp.layout("setstackcount auto"))
      return
    end

    local stack_count = count
    if current_layout == grid_layout then
      stack_count = math.ceil(math.sqrt(count))
    end

    stack_count = math.max(stack_count, 2)
    dispatch(hl.dsp.layout("setstackcount " .. tostring(stack_count)))
  end

  local function schedule_nstack_count_update()
    -- Hyprland keeps a disabled oneshot timer until reload, so never replace one.
    if stack_update_pending then
      return
    end
    stack_update_pending = true
    hl.timer(function()
      stack_update_pending = false
      update_nstack_count()
    end, { timeout = 25, type = "oneshot" })
  end

  local function dismiss_monocle_notice()
    if monocle_notice and monocle_notice:is_alive() then
      monocle_notice:dismiss()
    end
    monocle_notice = nil
  end

  local function update_monocle_notice()
    if current_layout ~= monocle_layout then
      dismiss_monocle_notice()
      return
    end

    local workspace = hl.get_active_workspace()
    local count = tiled_window_count(workspace)
    if count <= 1 then
      dismiss_monocle_notice()
      return
    end

    local text = "Monocle: " .. tostring(count) .. " windows"
    if monocle_notice and monocle_notice:is_alive() then
      monocle_notice:set_text(text)
      monocle_notice:set_timeout(60000)
      monocle_notice:pause()
    else
      monocle_notice = hl.notification.create({
        text = text,
        duration = 60000,
        icon = notification_icons.info,
        color = "rgba(edb443ff)",
        font_size = 13,
      })
      monocle_notice:pause()
    end
  end

  local function layout_name(layout)
    return layout_names[layout] or tostring(layout)
  end

  local function notify_layout(layout)
    hl.notification.create({
      text = "Layout: " .. layout_name(layout),
      duration = 1200,
      icon = notification_icons.info,
      color = "rgba(edb443ff)",
      font_size = 13,
    })
  end

  local function set_layout(layout)
    workspace_layouts[workspace_key()] = layout
    current_layout = layout
    hl.config({ general = { layout = hyprland_layout(layout) } })
    write_layout_state()

    if layout == quadrants_layout then
      dismiss_monocle_notice()
      schedule_nstack_count_update()
    elseif is_nstack_layout(layout) then
      dismiss_monocle_notice()
      schedule_nstack_count_update()
    else
      update_monocle_notice()
    end
  end

  _G.im_hyprland_set_layout = function(layout)
    if not layout_names[layout] then
      hl.notification.create({
        text = "Unknown layout: " .. tostring(layout),
        duration = 1800,
        icon = notification_icons.warning,
        color = "rgba(edb443ff)",
        font_size = 13,
      })
      return
    end

    set_layout(layout)
    notify_layout(layout)
  end

  local function sync_layout_for_active_workspace()
    current_layout = current_workspace_layout()
    hl.config({ general = { layout = hyprland_layout(current_layout) } })
    write_layout_state()

    if current_layout == quadrants_layout then
      dismiss_monocle_notice()
      schedule_nstack_count_update()
    elseif is_nstack_layout(current_layout) then
      dismiss_monocle_notice()
      schedule_nstack_count_update()
    else
      update_monocle_notice()
    end
  end

  local function cycle_layout(delta)
    local current_index = 1
    for index, layout in ipairs(layout_cycle) do
      if layout == current_layout then
        current_index = index
        break
      end
    end

    local next_index = ((current_index - 1 + delta) % #layout_cycle) + 1
    local next_layout = layout_cycle[next_index]
    set_layout(next_layout)
    notify_layout(next_layout)
  end

  local function toggle_columns_monocle()
    if current_layout == columns_layout then
      set_layout(monocle_layout)
    else
      set_layout(columns_layout)
    end
  end

  local function active_group_size()
    local window = hl.get_active_window()
    return window and window.group and window.group.size or 0
  end

  local function monocle_next()
    local window = hl.get_active_window()
    if is_tabbed_workspace(active_workspace()) then
      focus_tab(1)
    elseif window and window.group and window.group.size and window.group.size > 1 then
      dispatch(hl.dsp.group.next({ window = window_selector(window) }))
    elseif current_layout == monocle_layout then
      dispatch(hl.dsp.layout("cyclenext"))
      update_monocle_notice()
    else
      dispatch(hl.dsp.window.cycle_next({ next = true, tiled = true, floating = false }))
    end
  end

  local function monocle_prev()
    local window = hl.get_active_window()
    if is_tabbed_workspace(active_workspace()) then
      focus_tab(-1)
    elseif window and window.group and window.group.size and window.group.size > 1 then
      dispatch(hl.dsp.group.prev({ window = window_selector(window) }))
    elseif current_layout == monocle_layout then
      dispatch(hl.dsp.layout("cycleprev"))
      update_monocle_notice()
    else
      dispatch(hl.dsp.window.cycle_next({ next = false, tiled = true, floating = false }))
    end
  end

  local function focus_direction(direction)
    overview_trace("focus_direction " .. direction)
    if is_tabbed_workspace(active_workspace()) or active_group_size() > 1 or current_layout == monocle_layout then
      if direction == "up" or direction == "left" then
        monocle_prev()
      else
        monocle_next()
      end
      return
    end

    dispatch(hl.dsp.focus({ direction = direction }))
  end

  local function swap_direction(direction)
    if is_tabbed_workspace(active_workspace()) then
      move_tab((direction == "up" or direction == "left") and -1 or 1)
      return
    end

    if enable_nstack and is_nstack_layout(current_layout) and active_group_size() <= 1 then
      dispatch(hl.dsp.layout("swapdirection " .. direction))
      return
    end

    dispatch(hl.dsp.window.swap({ direction = direction }))
  end

  focus_workspace = function(workspace_id)
    -- binds.workspace_back_and_forth turns a re-focus of the current workspace into a jump away.
    local active = hl.get_active_workspace()
    if active and tostring(active.id) == tostring(workspace_id) then
      return
    end
    dispatch(hl.dsp.focus({ workspace = tostring(workspace_id), on_current_monitor = true }))
  end

  move_window_to_workspace = function(workspace_id, follow, window)
    local target_window = window or hl.get_active_window()
    local target_selector = window_selector(target_window)
    dispatch(hl.dsp.window.move({ workspace = tostring(workspace_id), follow = false, window = target_selector }))
    if follow then
      focus_workspace(workspace_id)
      if target_selector then
        dispatch(hl.dsp.focus({ window = target_selector }))
      end
    end
  end

  local function window_contains_point(window, x, y)
    local at = window and window.at
    local size = window and window.size
    if not at or not size then
      return false
    end

    local left = tonumber(at.x or at[1])
    local top = tonumber(at.y or at[2])
    local width = tonumber(size.x or size[1])
    local height = tonumber(size.y or size[2])
    if not left or not top or not width or not height then
      return false
    end

    return x >= left and x < left + width and y >= top and y < top + height
  end

  -- With follow_mouse=1, a bare focus dispatch does not survive the next
  -- pointer motion unless the cursor already sits inside the target window,
  -- so warp the cursor into the window when needed.
  local function focus_window_with_cursor(window)
    local selector = window_selector(window)
    if not selector then
      return false
    end

    local live = type(hl.get_window) == "function" and hl.get_window(selector) or window
    if not live then
      return false
    end

    dispatch(hl.dsp.focus({ window = selector }))

    local cursor = hl.get_cursor_pos and hl.get_cursor_pos()
    if cursor and window_contains_point(live, cursor.x, cursor.y) then
      return true
    end

    local center_x, center_y = window_center(live)
    dispatch(hl.dsp.cursor.move({ x = math.floor(center_x), y = math.floor(center_y) }))
    return true
  end

  -- Tabbed mode maximizes one tile and lets focus carry the maximize to the
  -- next. Windows are never regrouped, so the layout underneath stays intact.
  is_tabbed_workspace = function(workspace)
    return is_normal_workspace(workspace) and tabbed_workspaces[workspace_key(workspace)] ~= nil
  end

  local function maximized_window(workspace)
    local window = workspace and workspace.fullscreen_window
    return window and tonumber(window.fullscreen) == 1 and window or nil
  end

  local function set_maximized(window, enabled)
    dispatch(hl.dsp.window.fullscreen({
      mode = "maximized",
      action = enabled and "set" or "unset",
      layout_aware = false,
      window = window_selector(window),
    }))
  end

  local function same_group(left, right)
    return left.group ~= nil and left.group == right.group
  end

  -- Hidden tiles keep their real geometry, so the maximized window's own slot
  -- is the area the others leave uncovered. Returns the center of that area.
  local function uncovered_center(tabs, maximized)
    local area, moment_x, moment_y = 0, 0, 0
    local counted = {}
    local function add(window, sign)
      local geometry = tiled_window_geometry(window)
      if geometry then
        local size = sign * geometry.width * geometry.height
        area = area + size
        moment_x = moment_x + size * (geometry.x + geometry.width / 2)
        moment_y = moment_y + size * (geometry.y + geometry.height / 2)
      end
    end

    add(maximized, 1)
    for _, window in ipairs(tabs) do
      local x, y = window_center(window)
      local slot = x .. "," .. y
      if window.address ~= maximized.address and not same_group(window, maximized) and not counted[slot] then
        counted[slot] = true
        add(window, -1)
      end
    end
    if area <= 0 then
      return window_center(maximized)
    end

    -- Gaps skew the estimate, so line it up with the column it falls in.
    local x, y = moment_x / area, moment_y / area
    for _, window in ipairs(tabs) do
      local geometry = window.address ~= maximized.address and not same_group(window, maximized) and tiled_window_geometry(window)
      if geometry and math.abs(geometry.x + geometry.width / 2 - x) < geometry.width / 4 then
        return geometry.x + geometry.width / 2, y
      end
    end
    return x, y
  end

  local function tab_order(workspace)
    local tabs = tiled_windows(workspace)
    local maximized = maximized_window(workspace)
    if not maximized or maximized.floating then
      sort_windows_by_visual_position(tabs)
      return tabs
    end

    local x, y = uncovered_center(tabs, maximized)
    sort_windows_by_visual_position(tabs, function(window)
      if window.address == maximized.address or same_group(window, maximized) then
        return x, y
      end
      return window_center(window)
    end)
    return tabs
  end

  -- on_focus_under_fullscreen is global, so only override it while the active
  -- workspace is showing tabs and nothing anywhere is really fullscreen. The sync
  -- restores the maximize when the default policy drops it.
  local function apply_tabbed_focus_policy()
    local policy = is_tabbed_workspace(active_workspace()) and 1 or 2
    for _, workspace in ipairs(hl.get_workspaces()) do
      local window = workspace.fullscreen_window
      if window and tonumber(window.fullscreen) == 2 then
        policy = 2
      end
    end
    if policy ~= tabbed_focus_policy then
      tabbed_focus_policy = policy
      hl.config({ misc = { on_focus_under_fullscreen = policy } })
    end
  end

  -- Read back after a config reload, and by the WorkspaceTabs bar widget:
  -- workspace id, selected window, then every window in tab order.
  local function save_tabs()
    if not tabs_state_path or verify_config then
      return
    end

    local lines = {}
    for key, addresses in pairs(tabbed_workspaces) do
      local workspace = hl.get_workspace(key)
      local selected = workspace and workspace.fullscreen_window
      lines[#lines + 1] = table.concat({ key, selected and selected.address or "-", table.concat(addresses, " ") }, "\t")
    end
    table.sort(lines)

    local contents = table.concat(lines, "\n") .. "\n"
    if contents == saved_tabs then
      return
    end

    local file = io.open(tabs_state_path .. ".tmp", "w")
    if file then
      file:write(contents)
      file:close()
      os.rename(tabs_state_path .. ".tmp", tabs_state_path)
      saved_tabs = contents
    end
  end

  local function maximize_a_tab(workspace, tabs)
    local focused = hl.get_active_window()
    local target = tabs[1]
    for _, window in ipairs(tabs) do
      if (window.focus_history_id or 0) < (target.focus_history_id or 0) then
        target = window
      end
    end

    set_maximized(target, true)
    if focused and focused.floating and same_workspace(focused.workspace, workspace) then
      dispatch(hl.dsp.focus({ window = window_selector(focused) }))
    end
  end

  local function leave_tabbed_mode(workspace, key)
    tabbed_workspaces[key or workspace_key(workspace)] = nil
    apply_tabbed_focus_policy()
    local window = maximized_window(workspace)
    if window then
      set_maximized(window, false)
    end
    save_tabs()
    schedule_nstack_count_update()
  end

  local function sync_tabbed_workspaces()
    local keys = {}
    for key in pairs(tabbed_workspaces) do
      keys[#keys + 1] = key
    end

    for _, key in ipairs(keys) do
      local previous = tabbed_workspaces[key]
      local workspace = hl.get_workspace(key)
      local tabs = workspace and tab_order(workspace) or {}
      tabbed_workspaces[key] = window_address_list(tabs)

      -- A maximized window keeps that state when it moves elsewhere.
      local present = window_address_set(tabs)
      for _, address in ipairs(previous) do
        local window = not present[address] and hl.get_window("address:" .. address)
        if window and tonumber(window.fullscreen) == 1 and not is_tabbed_workspace(window.workspace) then
          set_maximized(window, false)
        end
      end

      if #tabs <= 1 then
        leave_tabbed_mode(workspace, key)
      else
        local maximized = maximized_window(workspace)
        if maximized and maximized.floating then
          set_maximized(maximized, false)
          maximized = nil
        end
        if not maximized and not workspace.fullscreen_window then
          maximize_a_tab(workspace, tabs)
        end
      end
    end

    apply_tabbed_focus_policy()
    save_tabs()
  end

  local function schedule_tabbed_sync()
    if tabbed_sync_pending then
      return
    end
    tabbed_sync_pending = true
    hl.timer(function()
      tabbed_sync_pending = false
      sync_tabbed_workspaces()
    end, { timeout = 25, type = "oneshot" })
  end

  local function restore_tabs()
    local file = tabs_state_path and io.open(tabs_state_path, "r")
    if not file then
      return
    end

    for line in file:lines() do
      local key, addresses = line:match("^(%d+)\t%S+\t(.*)$")
      if key and not tabbed_workspaces[key] then
        tabbed_workspaces[key] = {}
        for address in addresses:gmatch("%S+") do
          table.insert(tabbed_workspaces[key], address)
        end
      end
    end
    file:close()
    schedule_tabbed_sync()
  end

  local function toggle_tabbed_mode()
    local workspace = active_workspace()
    if not is_normal_workspace(workspace) then
      return
    end

    if is_tabbed_workspace(workspace) then
      local focused = hl.get_active_window()
      leave_tabbed_mode(workspace)
      focus_window_with_cursor(focused)
      return
    end

    local tabs = tab_order(workspace)
    if #tabs <= 1 then
      return
    end

    tabbed_workspaces[workspace_key(workspace)] = window_address_list(tabs)
    maximize_a_tab(workspace, tabs)
    apply_tabbed_focus_policy()
  end

  local function active_tab_index(workspace, tabs)
    local focused = hl.get_active_window()
    if not focused or focused.floating then
      focused = workspace.fullscreen_window
    end
    for index, window in ipairs(tabs) do
      if focused and window.address == focused.address then
        return index
      end
    end
    return 1
  end

  focus_tab = function(delta)
    local workspace = active_workspace()
    local tabs = tab_order(workspace)
    if #tabs > 0 then
      local index = (active_tab_index(workspace, tabs) - 1 + delta) % #tabs + 1
      dispatch(hl.dsp.focus({ window = window_selector(tabs[index]) }))
    end
  end

  move_tab = function(delta)
    local workspace = active_workspace()
    local tabs = tab_order(workspace)
    local index = active_tab_index(workspace, tabs)
    local target = tabs[index + delta]
    if not target or not maximized_window(workspace) or same_group(tabs[index], target) then
      return
    end

    -- Hyprland refuses to swap a maximized window.
    set_maximized(tabs[index], false)
    dispatch(hl.dsp.window.swap({ window = window_selector(tabs[index]), target = window_selector(target) }))
    set_maximized(tabs[index], true)
  end

  local function force_columns_layout()
    if is_tabbed_workspace(active_workspace()) then
      toggle_tabbed_mode()
    end
    set_layout(columns_layout)
  end

  local function cycle_layout_or_leave_tabbed_mode()
    if is_tabbed_workspace(active_workspace()) then
      toggle_tabbed_mode()
      return
    end

    cycle_layout(1)
  end

  local function copy_windows(workspace)
    local windows = {}
    if not workspace then
      return windows
    end

    for _, window in ipairs(hl.get_workspace_windows(workspace)) do
      if window and not window.hidden then
        windows[#windows + 1] = window
      end
    end

    return windows
  end

  local function swap_current_workspace_with(target_id)
    local current = active_workspace()
    if not current or not current.id or current.id == target_id then
      return
    end

    local target = hl.get_workspace(tostring(target_id))
    local current_windows = copy_windows(current)
    local target_windows = copy_windows(target)

    for _, window in ipairs(current_windows) do
      move_window_to_workspace(target_id, false, window)
    end

    for _, window in ipairs(target_windows) do
      move_window_to_workspace(current.id, false, window)
    end

    focus_workspace(current.id)
  end

  local function enter_workspace_swap_mode()
    hl.notification.create({
      text = "Swap with workspace 1-9",
      duration = 2200,
      icon = notification_icons.info,
      color = "rgba(edb443ff)",
      font_size = 13,
    })
    dispatch(hl.dsp.submap("swap-workspace"))
  end

  local function focus_next_empty_workspace()
    local workspace_id = find_empty_workspace(hl.get_active_monitor(), active_workspace_id())
    if workspace_id then
      focus_workspace(workspace_id)
    end
  end

  local function move_to_next_empty_workspace(follow)
    local window = hl.get_active_window()
    if not window then
      return
    end

    local workspace_id = find_empty_workspace(hl.get_active_monitor(), active_workspace_id())
    if workspace_id then
      move_window_to_workspace(workspace_id, follow, window)
    end
  end

  local function cycle_workspace(delta)
    local current = active_workspace_id()
    local next_workspace = ((current - 1 + delta) % max_workspace) + 1
    focus_workspace(next_workspace)
  end

  local function move_window_to_monitor(direction, follow)
    local window = hl.get_active_window()
    if not window then
      return
    end

    local original_monitor = hl.get_active_monitor()
    dispatch(hl.dsp.window.move({ monitor = direction, follow = follow, window = window_selector(window) }))

    if not follow and original_monitor then
      dispatch(hl.dsp.focus({ monitor = original_monitor }))
    end
  end

  local function move_window_to_empty_workspace_on_monitor(direction)
    local window = hl.get_active_window()
    local original_monitor = hl.get_active_monitor()
    local target_monitor = hl.get_monitor(direction)

    if not window or not original_monitor or not target_monitor or target_monitor == original_monitor then
      return
    end

    local workspace_id = find_empty_workspace(target_monitor, active_workspace_id())
    if not workspace_id then
      return
    end

    dispatch(hl.dsp.focus({ monitor = target_monitor }))
    focus_workspace(workspace_id)
    dispatch(hl.dsp.focus({ monitor = original_monitor }))
    move_window_to_workspace(workspace_id, false, window)
  end

  ctx.is_nstack_layout = is_nstack_layout
  ctx.hyprland_layout = hyprland_layout
  ctx.configure_quadrants_master = configure_quadrants_master
  ctx.update_nstack_count = update_nstack_count
  ctx.schedule_nstack_count_update = schedule_nstack_count_update
  ctx.dismiss_monocle_notice = dismiss_monocle_notice
  ctx.update_monocle_notice = update_monocle_notice
  ctx.layout_name = layout_name
  ctx.notify_layout = notify_layout
  ctx.set_layout = set_layout
  ctx.sync_layout_for_active_workspace = sync_layout_for_active_workspace
  ctx.cycle_layout = cycle_layout
  ctx.toggle_columns_monocle = toggle_columns_monocle
  ctx.active_group_size = active_group_size
  ctx.monocle_next = monocle_next
  ctx.monocle_prev = monocle_prev
  ctx.focus_direction = focus_direction
  ctx.swap_direction = swap_direction
  ctx.focus_workspace = focus_workspace
  ctx.move_window_to_workspace = move_window_to_workspace
  ctx.is_tabbed_workspace = is_tabbed_workspace
  ctx.apply_tabbed_focus_policy = apply_tabbed_focus_policy
  ctx.schedule_tabbed_sync = schedule_tabbed_sync
  ctx.restore_tabs = restore_tabs
  ctx.toggle_tabbed_mode = toggle_tabbed_mode
  ctx.force_columns_layout = force_columns_layout
  ctx.cycle_layout_or_leave_tabbed_mode = cycle_layout_or_leave_tabbed_mode
  ctx.copy_windows = copy_windows
  ctx.swap_current_workspace_with = swap_current_workspace_with
  ctx.enter_workspace_swap_mode = enter_workspace_swap_mode
  ctx.focus_next_empty_workspace = focus_next_empty_workspace
  ctx.move_to_next_empty_workspace = move_to_next_empty_workspace
  ctx.cycle_workspace = cycle_workspace
  ctx.move_window_to_monitor = move_window_to_monitor
  ctx.move_window_to_empty_workspace_on_monitor = move_window_to_empty_workspace_on_monitor
end

return M
