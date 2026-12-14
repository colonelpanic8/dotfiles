import addon_utils
import bpy

MODULE = "bl_ext.system.mcp"


def _enable():
    if MODULE not in bpy.context.preferences.addons:
        addon_utils.enable(MODULE, default_set=True, persistent=True)


def register():
    # Extension repositories are not importable until startup finishes.
    bpy.app.timers.register(_enable, first_interval=0.0)


def unregister():
    pass
