namespace AstalTray {
    /**
     * An icon image sent by a tray app.
     */
    public struct Pixmap {
        /** Width of the image in pixels. */
        int width;
        /** Height of the image in pixels. */
        int height;
        /** Image data in ARGB32 format, in network byte order. */
        uint8[] bytes;

        internal static Pixmap from_variant(GLib.Variant variant) {
            Pixmap pixmap = new Pixmap();

            int width, height;
            Variant data;

            variant.get("(ii@ay)", out width, out height, out data);
            pixmap.width = width;
            pixmap.height = height;
            pixmap.bytes = data.get_data_as_bytes().get_data();

            return pixmap;
        }

        internal static Pixmap[] array_from_variant(GLib.Variant variant) {
            Pixmap[] icons = new Pixmap[0];

            GLib.VariantIter iter = variant.iterator();

            GLib.Variant child;
            while ((child = iter.next_value()) != null) {
                Pixmap pm = Pixmap.from_variant(child);
                icons += pm;
            }
            return icons;
        }
    }

    /**
     * The tooltip of a tray item.
     */
    public struct Tooltip {
        /** Name of the tooltip icon, may be empty. */
        string icon_name;
        /** Images of the tooltip icon, used if there is no icon name. */
        Pixmap[] icon;
        /** Title of the tooltip. */
        string title;
        /** Description of the tooltip, may contain markup. */
        string description;

        internal static Tooltip from_variant(GLib.Variant variant) {
            Tooltip tooltip = Tooltip();

            string icon_name;
            GLib.Variant icons;
            string title;
            string description;

            variant.get("(s@a(iiay)ss)", out icon_name, out icons, out title, out description);
            tooltip.icon_name = icon_name;
            tooltip.icon = Pixmap.array_from_variant(icons);
            tooltip.title = title;
            tooltip.description = description;

            return tooltip;
        }
    }

    /**
     * The kind of app a tray item belongs to.
     */
    [DBus (use_string_marshalling=true)]
    public enum Category {
        /** A regular application, the default. */
        [DBus (value="ApplicationStatus"), Description (nick="ApplicationStatus")]
        APPLICATION,

        /** A communication app, like a messenger or mail client. */
        [DBus (value="Communications"), Description (nick="Communications")]
        COMMUNICATIONS,

        /** A system service, like a disk indexer. */
        [DBus (value="SystemServices"), Description (nick="SystemServices")]
        SYSTEM,

        /** Hardware status, like battery or network. */
        [DBus (value="Hardware"), Description (nick="Hardware")]
        HARDWARE;

        /** The name of this category as used by the StatusNotifierItem spec. */
        public string to_nick() {
            var enumc = (EnumClass)typeof(Category).class_ref();
            unowned var eval = enumc.get_value(this);
            return eval.value_nick;
        }

        public static extern Category from_string(string value) throws Error;
    }

    /**
     * The status of a tray item.
     */
    [DBus (use_string_marshalling=true)]
    public enum Status {
        /** The item is not important right now and may be hidden. */
        [DBus (value="Passive"), Description (nick="Passive")]
        PASSIVE,

        /** The item is active and should be shown. */
        [DBus (value="Active"), Description (nick="Active")]
        ACTIVE,

        /** The item needs the attention of the user. */
        [DBus (value="NeedsAttention"), Description (nick="NeedsAttention")]
        NEEDS_ATTENTION;

        /** The name of this status as used by the StatusNotifierItem spec. */
        public string to_nick() {
            var enumc = (EnumClass)typeof(Status).class_ref();
            unowned var eval = enumc.get_value(this);
            return eval.value_nick;
        }

        public static extern Status from_string(string value) throws Error;
    }

    [DBus (name="org.kde.StatusNotifierItem")]
    internal interface IItem : DBusProxy {
        // public abstract string Id { owned get; }
        // public abstract Category Category { get; }
        // public abstract string Title { owned get; }
        // public abstract Status Status { get; }
        // public abstract Tooltip? ToolTip { owned get; }
        // public abstract string IconThemePath { owned get; }
        // public abstract bool ItemIsMenu { get; }
        // public abstract ObjectPath? Menu { owned get; }
        // public abstract string IconName { owned get; }
        // public abstract Pixmap[] IconPixmap { owned get; }
        // public abstract string AttentionIconName { owned get; }
        // public abstract Pixmap[] AttentionIconPixmap { owned get; }
        // public abstract string OverlayIconName { owned get; }
        // public abstract Pixmap[] OverlayIconPixmap { owned get; }

        public abstract void ContexMenu(int x, int y) throws DBusError, IOError;
        public abstract void Activate(int x, int y) throws DBusError, IOError;
        public abstract void SecondaryActivate(int x, int y) throws DBusError, IOError;
        public abstract void Scroll(int delta, string orientation) throws DBusError, IOError;

        public signal void NewTitle();
        public signal void NewIcon();
        public signal void NewAttentionIcon();
        public signal void NewOverlayIcon();
        public signal void NewToolTip();
        public signal void NewStatus(string status);
    }

    /**
     * An item in the system tray, as registered by an app through the
     * [[https://www.freedesktop.org/wiki/Specifications/StatusNotifierItem/|StatusNotifierItem]]
     * protocol.
     */
    public class TrayItem : Object {
        private IItem proxy;
        private uint update_source = 0;
        private bool detached = false;

        /** The Title of the TrayItem */
        public string? title { get; private set; }

        /** The category this item belongs to */
        public Category category { get; private set; }

        /** The current status of this item */
        public Status status { get; private set; }

        /** The tooltip of this item */
        public Tooltip? tooltip { get; private set; }

        /**
         * A markup representation of the tooltip. This is basically equvivalent
         * to `tooltip.title \n tooltip.description`
         */
        public string tooltip_markup {
            owned get {
                if (tooltip == null) return "";

                var tt = GLib.Markup.escape_text(tooltip.title);
                if (tooltip.description != "") tt += "\n" + tooltip.description;

                return tt;
            }
        }

        /**
         * A text representation of the tooltip. This is basically equvivalent
         * to `tooltip.title \n tooltip.description.`
         */
        public string tooltip_text {
            owned get {
                if (tooltip == null) return "";

                var tt = tooltip.title;
                if (tooltip.description != "") tt += "\n" + tooltip.description;

                return tt;
            }
        }

        /** the id of the item. This id is specified by the tray app.*/
        public string? id { get; private set; }

        /**
         * If set, this only supports the menu, so showing the menu should be prefered
         * over calling [method@AstalTray.TrayItem.activate].
         */
        public bool is_menu { get; private set; default = true; }

        /**
         * The icon theme path, where to look for the [property@AstalTray.TrayItem:icon-name].
         * It is recommended to use the [property@AstalTray.TrayItem:gicon] property,
         * which does the icon lookups for you.
         */
        public string? icon_theme_path { get; private set; }

        // icon properties from the dbus for internal use only
        private string IconName;
        private Pixmap[] IconPixmap;
        private string AttentionIconName;
        private Pixmap[] AttentionIconPixmap;
        private string OverlayIconName;
        private Pixmap[] OverlayIconPixmap;

        /**
         * The name of the icon. This should be looked up in the [property@AstalTray.TrayItem:icon-theme-path]
         * if set or in the currently used icon theme otherwise.
         * It is recommended to use the [property@AstalTray.TrayItem:gicon] property,
         * which does the icon lookups for you.
         */
        public string? icon_name {
            owned get {
                return status == Status.NEEDS_ATTENTION ? AttentionIconName : IconName;
            }
        }

        /**
         * A pixbuf containing the icon.
         * It is recommended to use the [property@AstalTray.TrayItem:gicon] property,
         * which does the icon lookups for you.
         */
        public Gdk.Pixbuf? icon_pixbuf { owned get { return _get_icon_pixbuf(); } }

        /**
         * Contains the items icon. This property is intended to be used with the gicon property
         * of the Icon widget and the recommended way to display the icon.
         * This property unifies the [property@AstalTray.TrayItem:icon-name],
         * [property@AstalTray.TrayItem:icon-theme-path] and [property@AstalTray.TrayItem:icon-pixbuf] properties.
         */
        public GLib.Icon? gicon { get; private set; }

        /** The id of the item used to uniquely identify the TrayItems by this lib.*/
        public string item_id { get; private set; }

        /** The object path to the dbusmenu */
        public ObjectPath? menu_path { get; private set; }

        private DBusMenu.Importer? menu_importer;

        /**
         * The MenuModel describing the menu for this TrayItem to be used with a MenuButton or PopoverMenu.
         * The actions for this menu are defined in [property@AstalTray.TrayItem:action-group].
         */
        public MenuModel? menu_model {
            owned get {
                if (menu_importer == null) return null;
                return menu_importer.model;
            }
        }

        /**
         * The ActionGroup containing the actions for the menu. All actions have the `dbusmenu` prefix and are
         * setup to work with the [property@AstalTray.TrayItem:menu-model]. Make sure to insert this action group
         * into a parent widget of the menu, eg the MenuButton for which the MenuModel for this TrayItem is set.
         */
        public ActionGroup? action_group {
            owned get {
                if (menu_importer == null) return null;
                return menu_importer.action_group;
            }
        }

        /** Emitted after the properties of the item were updated. */
        public signal void changed();

        /**
         * Emitted once the item has fetched its properties. Items are only
         * added to [class@AstalTray.Tray] after this.
         */
        public signal void ready();

        private string service;
        private string path;

        internal TrayItem(string service, string path) {
            item_id = service + path;
            this.service = service;
            this.path = path;
        }

        private bool is_ready = false;

        // returns false if the item should be dropped. An item that is still
        // not ready after the retries stays pending, and becomes ready with
        // the first fetch that succeeds after a signal or a re-registration.
        internal async bool setup() {
            try {
                proxy = yield Bus.get_proxy(
                    BusType.SESSION,
                    service,
                    path,
                    DBusProxyFlags.DO_NOT_LOAD_PROPERTIES
                );
            } catch (Error err) {
                warning("cannot set up tray item %s: %s", item_id, err.message);
                return false;
            }

            if (detached) return false;

            // connect before the first fetch, so changes made while it runs are not lost
            proxy.g_signal.connect(handle_signal);
            proxy.notify["g-name-owner"].connect(on_name_owner_changed);

            // some apps register the item before they export it
            uint delay = SETUP_RETRY_INITIAL_DELAY;
            for (int attempt = 0;; attempt++) {
                try {
                    yield fetch_all_properties();
                    return !detached;
                } catch (Error err) {
                    if (detached) return false;

                    if (is_ready) return true;

                    if (
                        err is DBusError.SERVICE_UNKNOWN ||
                        err is DBusError.NAME_HAS_NO_OWNER ||
                        proxy.g_name_owner == null
                    ) {
                        warning("cannot set up tray item %s: %s", item_id, err.message);
                        detach();
                        return false;
                    }

                    if (attempt >= SETUP_RETRIES) {
                        debug("tray item %s is still not ready: %s", item_id, err.message);
                        return true;
                    }
                    debug("tray item %s is not ready yet: %s", item_id, err.message);
                }

                yield wait(delay);
                if (detached) return false;
                if (is_ready) return true;
                delay = uint.min(delay * 2, SETUP_RETRY_MAX_DELAY);
            }
        }

        private const int SETUP_RETRIES = 9;
        private const uint SETUP_RETRY_INITIAL_DELAY = 100;
        private const uint SETUP_RETRY_MAX_DELAY = 5000;

        private async void wait(uint ms) {
            Timeout.add(ms, () => {
                wait.callback();
                return Source.REMOVE;
            });
            yield;
        }

        internal signal void vanished();

        // fetches the properties again if the item is still pending
        internal void retry_setup() {
            if (detached || is_ready || proxy == null) return;
            refresh_all_properties.begin();
        }

        private void on_name_owner_changed() {
            if (detached || proxy.g_name_owner != null) return;
            vanished();
        }

        private void update_gicon() {
            if ((icon_name != null) && (icon_name != "")) {
                if (
                    GLib.Path.is_absolute(icon_name) &&
                    GLib.FileUtils.test(icon_name, GLib.FileTest.EXISTS)
                ) {
                    gicon = new GLib.FileIcon(GLib.File.new_for_path(icon_name));
                } else if ((icon_theme_path != null) && (icon_theme_path != "")) {
                    string? path = lookup_icon_in_theme(icon_name, icon_theme_path);
                    if (path != null) {
                        gicon = new GLib.FileIcon(GLib.File.new_for_path(path));
                    } else {
                        gicon = new GLib.ThemedIcon(icon_name);
                    }
                } else {
                    gicon = new GLib.ThemedIcon(icon_name);
                }
            } else {
                Pixmap[] pixmaps = (status == Status.NEEDS_ATTENTION)
                    ? AttentionIconPixmap
                    : IconPixmap;
                gicon = pixmap_to_pixbuf(pixmaps);
            }
        }

        private void handle_signal(
            DBusProxy proxy,
            string? sender_name,
            string signal_name,
            Variant parameters
        ) {
            if (update_source != 0) return;
            update_source = GLib.Timeout.add(10, () => {
                update_source = 0;
                refresh_all_properties.begin();
                return Source.REMOVE;
            });
        }

        internal void detach() {
            detached = true;
            if (update_source != 0) {
                Source.remove(update_source);
                update_source = 0;
            }
            if (proxy != null) {
                proxy.g_signal.disconnect(handle_signal);
                proxy.notify["g-name-owner"].disconnect(on_name_owner_changed);
            }
            set_menu_importer(null);
        }

        private void set_menu_importer(DBusMenu.Importer? importer) {
            if (menu_importer == importer) return;
            bool had_importer = menu_importer != null;
            if (menu_importer != null) {
                menu_importer.notify["model"].disconnect(on_menu_model_changed);
            }
            menu_importer = importer;
            if (menu_importer != null) {
                menu_importer.notify["model"].connect(on_menu_model_changed);
            }
            if (had_importer) on_menu_model_changed();
        }

        private void on_menu_model_changed() {
            notify_property("menu-model");
            notify_property("action-group");
        }

        private static string? expected_property_type(string prop_name) {
            switch (prop_name) {
                case "Category":
                case "Id":
                case "Title":
                case "Status":
                case "IconThemePath":
                case "IconName":
                case "AttentionIconName":
                case "OverlayIconName":
                    return "s";
                case "ItemIsMenu":
                    return "b";
                case "Menu":
                    return "o";
                case "ToolTip":
                    return "(sa(iiay)ss)";
                case "IconPixmap":
                case "AttentionIconPixmap":
                case "OverlayIconPixmap":
                    return "a(iiay)";
                default:
                    return null;
            }
        }

        private void set_dbus_property(string prop_name, Variant prop_value) {
            var expected = expected_property_type(prop_name);
            if (expected == null) return;
            if (!prop_value.is_of_type(new VariantType(expected))) {
                debug(
                    "%s: ignoring property %s of type %s, expected %s",
                    item_id,
                    prop_name,
                    prop_value.get_type_string(),
                    expected
                );
                return;
            }

            try {
                switch (prop_name) {
                    case "Category": {
                        var new_category = Category.from_string(prop_value.get_string());
                        if (category != new_category) {
                            category = new_category;
                        }
                        break;
                    }
                    case "Id": {
                        var new_id = prop_value.get_string();
                        if (id != new_id) {
                            id = new_id;
                        }
                        break;
                    }
                    case "Title": {
                        var new_title = prop_value.get_string();
                        if (title != new_title) {
                            title = new_title;
                        }
                        break;
                    }
                    case "Status": {
                        var new_status = Status.from_string(prop_value.get_string());
                        if (status != new_status) {
                            status = new_status;
                            update_gicon();
                            notify_property("icon-name");
                            notify_property("icon-pixbuf");
                        }
                        break;
                    }
                    case "ToolTip": {
                        var old_markup = tooltip_markup;
                        tooltip = Tooltip.from_variant(prop_value);
                        if (tooltip_markup != old_markup) {
                            notify_property("tooltip-markup");
                            notify_property("tooltip-text");
                        }
                        break;
                    }
                    case "IconThemePath": {
                        var new_path = prop_value.get_string();
                        if (icon_theme_path != new_path) {
                            icon_theme_path = new_path;
                            update_gicon();
                        }
                        break;
                    }
                    case "ItemIsMenu": {
                        var new_is_menu = prop_value.get_boolean();
                        if (is_menu != new_is_menu) {
                            is_menu = new_is_menu;
                        }
                        break;
                    }
                    case "Menu": {
                        var new_menu_path = (ObjectPath)prop_value.get_string();
                        if (new_menu_path != menu_path) {
                            menu_path = new_menu_path;
                            if (menu_path != null) {
                                set_menu_importer(new DBusMenu.Importer(
                                    proxy.get_name_owner(),
                                    menu_path
                                ));
                            } else {
                                set_menu_importer(null);
                            }
                        }
                        break;
                    }
                    case "IconName": {
                        var new_icon_name = prop_value.get_string();
                        if (IconName != new_icon_name) {
                            IconName = new_icon_name;
                            update_gicon();
                            notify_property("icon-name");
                        }
                        break;
                    }
                    case "IconPixmap": {
                        IconPixmap = Pixmap.array_from_variant(prop_value);
                        update_gicon();
                        notify_property("icon-pixbuf");
                        break;
                    }
                    case "AttentionIconName": {
                        var new_attention_icon_name = prop_value.get_string();
                        if (AttentionIconName != new_attention_icon_name) {
                            AttentionIconName = new_attention_icon_name;
                            update_gicon();
                            notify_property("icon-name");
                        }
                        break;
                    }
                    case "AttentionIconPixmap": {
                        AttentionIconPixmap = Pixmap.array_from_variant(prop_value);
                        update_gicon();
                        notify_property("icon-pixbuf");
                        break;
                    }
                    case "OverlayIconName": {
                        var new_overlay_icon_name = prop_value.get_string();
                        if (OverlayIconName != new_overlay_icon_name) {
                            OverlayIconName = new_overlay_icon_name;
                        }
                        break;
                    }
                    case "OverlayIconPixmap": {
                        OverlayIconPixmap = Pixmap.array_from_variant(prop_value);
                        break;
                    }
                }
            } catch (Error e) {
                // silently ignore
            }
        }

        private async void refresh_all_properties() {
            try {
                yield fetch_all_properties();
            } catch (Error e) {
                // silently ignore
            }
        }

        private async void fetch_all_properties() throws Error {
            Variant parameters = yield proxy.g_connection.call(
                proxy.g_name,
                proxy.g_object_path,
                "org.freedesktop.DBus.Properties",
                "GetAll",
                new Variant("(s)", proxy.g_interface_name),
                new VariantType("(a{sv})"),
                DBusCallFlags.NONE,
                -1,
                null
            );

            if (detached) return;

            VariantIter prop_iter;
            parameters.get("(a{sv})", out prop_iter);

            string prop_key;
            Variant prop_value;

            this.freeze_notify();
            while (prop_iter.next("{sv}", out prop_key, out prop_value)) {
                set_dbus_property(prop_key, prop_value);
            }
            this.thaw_notify();
            this.changed();

            if (!is_ready) {
                is_ready = true;
                ready();
            }
        }

        /**
         * tells the tray app that its menu is about to be opened,
         * so it can update the menu if needed. You should call this method
         * before openening the menu.
         */
        public void about_to_show() {
            if (menu_path == null) return;
            try {
                Bus.get_sync(BusType.SESSION).call_sync(
                    this.proxy.g_name_owner,
                    menu_path,
                    "com.canonical.dbusmenu",
                    "AboutToShow",
                    new Variant("(i)", 0),
                    null,
                    DBusCallFlags.NONE,
                    -1,
                    null
                );
            } catch (Error r) {
                // silently ignore
            }
        }

        /**
         * Send an activate request to the tray app.
         */
        public void activate(int x, int y) {
            try {
                proxy.Activate(x, y);
            } catch (Error e) {
                if ((e.domain != DBusError.quark()) || (e.code != DBusError.UNKNOWN_METHOD)) {
                    warning(e.message);
                }
            }
        }

        /**
         * Send a secondary activate request to the tray app.
         */
        public void secondary_activate(int x, int y) {
            try {
                proxy.SecondaryActivate(x, y);
            } catch (Error e) {
                if ((e.domain != DBusError.quark()) || (e.code != DBusError.UNKNOWN_METHOD)) {
                    warning(e.message);
                }
            }
        }

        /**
         * Send a scroll request to the tray app.
         * valid values for the orientation are "horizontal" and "vertical".
         */
        public void scroll(int delta, string orientation) {
            try {
                proxy.Scroll(delta, orientation);
            } catch (Error e) {
                if ((e.domain != DBusError.quark()) || (e.code != DBusError.UNKNOWN_METHOD)) {
                    warning("%s\n", e.message);
                }
            }
        }

        private IconThemeIndex? theme_index;

        private string? lookup_icon_in_theme(string icon_name, string theme_path) {
            if (theme_index == null || theme_index.theme_path != theme_path) {
                theme_index = IconThemeIndex.get_for_path(theme_path);
            }
            return theme_index.lookup(icon_name);
        }

        private Gdk.Pixbuf? _get_icon_pixbuf() {
            Pixmap[] pixmaps = (status == Status.NEEDS_ATTENTION)
                ? AttentionIconPixmap
                : IconPixmap;

            return pixmap_to_pixbuf(pixmaps);
        }

        private static bool pixmap_is_valid(Pixmap pixmap) {
            if (pixmap.width <= 0 || pixmap.height <= 0) return false;
            if (pixmap.width > int.MAX / 4 / pixmap.height) return false;
            return pixmap.bytes.length >= pixmap.width * pixmap.height * 4;
        }

        private Gdk.Pixbuf? pixmap_to_pixbuf(Pixmap[] pixmaps) {
            if (pixmaps == null || pixmaps.length <= 0) return null;

            int best = -1;
            for (int i = 0; i < pixmaps.length; i++) {
                if (!pixmap_is_valid(pixmaps[i])) continue;
                if (best < 0 || pixmaps[best].width < pixmaps[i].width) best = i;
            }

            if (best < 0) return null;

            Pixmap pixmap = pixmaps[best];
            uint8[] image_data = pixmap.bytes.copy();

            for (int i = 0; i < pixmap.width * pixmap.height * 4; i += 4) {
                uint8 alpha = image_data[i];
                image_data[i] = image_data[i + 1];
                image_data[i + 1] = image_data[i + 2];
                image_data[i + 2] = image_data[i + 3];
                image_data[i + 3] = alpha;
            }

            return new Gdk.Pixbuf.from_bytes(
                new Bytes(image_data),
                Gdk.Colorspace.RGB,
                true,
                8,
                (int)pixmap.width,
                (int)pixmap.height,
                (int)(pixmap.width * 4)
            );
        }

        /** A JSON representation of the item, as printed by the `astal-tray` CLI. */
        public string to_json_string() {
            var generator = new Json.Generator();
            generator.set_root(to_json());
            return generator.to_data(null);
        }

        internal Json.Node to_json() {
            return new Json.Builder()
                .begin_object()
                .set_member_name("item_id")
                .add_string_value(item_id)
                .set_member_name("id")
                .add_string_value(id)
                .set_member_name("bus_name")
                .add_string_value(proxy.g_name)
                .set_member_name("object_path")
                .add_string_value(proxy.g_object_path)
                .set_member_name("title")
                .add_string_value(title)
                .set_member_name("status")
                .add_string_value(status.to_nick())
                .set_member_name("category")
                .add_string_value(category.to_nick())
                .set_member_name("tooltip")
                .add_string_value(tooltip_markup)
                .set_member_name("icon_theme_path")
                .add_string_value(icon_theme_path)
                .set_member_name("icon_name")
                .add_string_value(icon_name)
                .set_member_name("menu_path")
                .add_string_value(menu_path)
                .set_member_name("is_menu")
                .add_boolean_value(is_menu)
                .end_object()
                .get_root();
        }
    }
}
