import QtQuick
import Quickshell
import Quickshell.Hyprland
import Quickshell.Io
import Quickshell.Widgets
import qs.Common
import qs.Services
import qs.Widgets
import qs.Modules.Plugins

PluginComponent {
    id: root

    // Written by save_tabs in dotfiles/config/hypr/hyprland/layouts.lua.
    readonly property string statePath: Quickshell.env("XDG_RUNTIME_DIR") + "/hyprland-tabs-" + Quickshell.env("HYPRLAND_INSTANCE_SIGNATURE")
    property var tabbedWorkspaces: ({})

    readonly property int workspaceId: Hyprland.monitors.values.find(m => m.name === parentScreen?.name)?.activeWorkspace?.id ?? -1
    readonly property var current: tabbedWorkspaces[workspaceId] ?? null
    readonly property var tabs: {
        const windows = Hyprland.toplevels.values;
        return (current?.addresses ?? []).map(address => windows.find(w => w.address === address)).filter(w => w);
    }

    // The bar shrinks a widget between these sizes before moving it to overflow.
    readonly property real chrome: (barConfig?.widgetPadding ?? SettingsData.barWidgetPaddingDefault) * (widgetThickness / 30) * 2 + tabSpacing * Math.max(0, tabs.length - 1)
    readonly property real naturalPrimarySize: tabs.length * 200 + chrome
    readonly property real minimumPrimarySize: tabs.length * (iconSize + Theme.spacingS * 2) + chrome
    property real allottedPrimarySize: 0

    readonly property real tabSpacing: 2
    readonly property real tabWidth: Math.floor(((allottedPrimarySize || naturalPrimarySize) - chrome) / Math.max(1, tabs.length))
    readonly property bool showTitles: tabWidth >= iconSize + 60

    function load(text) {
        const result = {};
        text.replace(/0x/g, "").split("\n").forEach(line => {
            const fields = line.split("\t");
            if (fields.length === 3)
                result[fields[0]] = {
                    "selected": fields[1],
                    "addresses": fields[2].split(" ")
                };
        });
        tabbedWorkspaces = result;
    }

    onTabsChanged: setVisibilityOverride(tabs.length > 1)
    Component.onCompleted: setVisibilityOverride(tabs.length > 1)

    FileView {
        path: root.statePath
        watchChanges: true
        printErrors: false
        onFileChanged: reload()
        onLoaded: root.load(text())
        onLoadFailed: root.tabbedWorkspaces = {}
    }

    horizontalBarPill: Component {
        Row {
            spacing: root.tabSpacing
            height: root.widgetThickness

            Repeater {
                model: ScriptModel {
                    values: root.tabs
                }

                delegate: Rectangle {
                    id: tab

                    required property var modelData
                    readonly property bool selected: modelData.address === root.current?.selected
                    readonly property string appId: Paths.moddedAppId(modelData.wayland?.appId ?? "")

                    width: root.tabWidth
                    height: root.widgetThickness - 4
                    anchors.verticalCenter: parent.verticalCenter
                    radius: Theme.cornerRadius
                    color: selected ? Theme.selectedContainer : mouseArea.containsMouse ? Theme.withAlpha(Theme.onSurface, Theme.stateLayerHover) : "transparent"

                    IconImage {
                        id: icon
                        anchors.verticalCenter: parent.verticalCenter
                        x: root.showTitles ? Theme.spacingS : (parent.width - width) / 2
                        implicitSize: root.iconSize
                        source: tab.appId ? Paths.getAppIcon(tab.appId, DesktopEntries.heuristicLookup(tab.appId)) : ""
                        asynchronous: true
                    }

                    StyledText {
                        visible: root.showTitles
                        anchors.left: icon.right
                        anchors.leftMargin: Theme.spacingXS
                        anchors.right: parent.right
                        anchors.rightMargin: Theme.spacingS
                        anchors.verticalCenter: parent.verticalCenter
                        text: tab.modelData.title
                        textFormat: Text.PlainText
                        elide: Text.ElideRight
                        maximumLineCount: 1
                        font.pixelSize: root.textSize
                        color: tab.selected ? Theme.onSelectedContainer : Theme.widgetTextColor
                    }

                    MouseArea {
                        id: mouseArea
                        anchors.fill: parent
                        hoverEnabled: true
                        cursorShape: Qt.PointingHandCursor
                        onClicked: HyprlandService.focusWindow(tab.modelData.address)
                    }
                }
            }
        }
    }
}
