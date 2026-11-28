namespace AstalTray {
    [DBus (name="org.kde.StatusNotifierWatcher")]
    internal interface IWatcher : Object {
        public abstract string[] RegisteredStatusNotifierItems { owned get; }
        public abstract int ProtocolVersion { get; }

        public abstract void RegisterStatusNotifierItem(
            string service,
            BusName sender
        ) throws DBusError, IOError;
        public abstract void RegisterStatusNotifierHost(string service) throws DBusError, IOError;

        public signal void StatusNotifierItemRegistered(string service);
        public signal void StatusNotifierItemUnregistered(string service);
        public signal void StatusNotifierHostRegistered();
        public signal void StatusNotifierHostUnregistered();
    }
    /**
     * Get the singleton instance of [class@AstalTray.Tray]
     */
    public Tray get_default() {
        return Tray.get_default();
    }

    /**
     * The system tray. It acts as the StatusNotifierWatcher if no other process
     * does, and as a StatusNotifierHost, and keeps track of the registered
     * [class@AstalTray.TrayItem]s.
     */
    public class Tray : Object {
        private static Tray? instance;

        /**
         * Get the singleton instance of [class@AstalTray.Tray]
         */
        public static unowned Tray get_default() {
            if (instance == null) instance = new Tray();

            return instance;
        }

        private StatusNotifierWatcher watcher;
        private IWatcher proxy;

        private HashTable<string, TrayItem> _items = new HashTable<string, TrayItem>(
            str_hash,
            str_equal
        );
        private HashTable<string, TrayItem> _pending_items = new HashTable<string, TrayItem>(
            str_hash,
            str_equal
        );

        /**
         * List of currently registered tray items
         */
        public List<weak TrayItem> items { owned get { return _items.get_values(); } }

        private ListStore _items_store;

        /**
         * ListModel containing the currently registered tray items.
         */
        public ListModel items_model { get { return this._items_store; } }

        /**
         * emitted when a new tray item was added.
         */
        public signal void item_added(string item_id) {
            notify_property("items");
        }

        /**
         * emitted when a tray item was removed.
         */
        public signal void item_removed(string item_id) {
            notify_property("items");
        }

        construct {
            this._items_store = new ListStore(typeof(TrayItem));
            Bus.own_name(
                BusType.SESSION,
                "org.kde.StatusNotifierWatcher",
                BusNameOwnerFlags.NONE,
                start_watcher,
                stop_host,
                start_host
            );
        }

        private void start_watcher(DBusConnection conn) {
            try {
                watcher = new StatusNotifierWatcher();
                conn.register_object("/StatusNotifierWatcher", watcher);
                watcher.StatusNotifierItemRegistered.connect(on_item_register);
                watcher.StatusNotifierItemUnregistered.connect(on_item_unregister);
            } catch (Error err) {
                critical(err.message);
            }
        }

        private void stop_host() {
            if (proxy == null) return;

            SignalHandler.disconnect_by_data(proxy, this);
            proxy = null;

            reset_items();
            foreach (string item in watcher.RegisteredStatusNotifierItems) {
                on_item_register(item);
            }
        }

        private void reset_items() {
            _pending_items.foreach((_, item) => item.detach());
            _pending_items.remove_all();
            string[] removed = {};
            _items.foreach((service, item) => {
                item.detach();
                removed += service;
            });
            _items.remove_all();
            _items_store.remove_all();

            foreach (var service in removed) {
                item_removed(service);
            }
        }

        private void start_host() {
            if (proxy != null) return;

            try {
                proxy = Bus.get_proxy_sync(
                    BusType.SESSION,
                    "org.kde.StatusNotifierWatcher",
                    "/StatusNotifierWatcher"
                );

                proxy.StatusNotifierItemRegistered.connect(on_item_register);
                proxy.StatusNotifierItemUnregistered.connect(on_item_unregister);

                proxy.notify["g-name-owner"].connect(() => {
                    // stop_host picks up the items if we acquire the watcher name
                    if (((DBusProxy)proxy).g_name_owner == null)
                        return;

                    reset_items();
                    foreach (string item in proxy.RegisteredStatusNotifierItems) {
                        on_item_register(item);
                    }
                });

                foreach (string item in proxy.RegisteredStatusNotifierItems) {
                    on_item_register(item);
                }
            } catch (Error err) {
                critical("cannot get proxy: %s", err.message);
            }
        }

        // some watchers omit the default path
        private static string normalize_service(string service) {
            return service.contains("/") ? service : service + "/StatusNotifierItem";
        }

        private void on_item_register(string registered) {
            var service = normalize_service(registered);
            if (_items.contains(service)) return;
            var pending = _pending_items.lookup(service);
            if (pending != null) {
                pending.retry_setup();
                return;
            }

            var parts = service.split("/", 2);
            TrayItem item = new TrayItem(parts[0], "/" + parts[1]);
            _pending_items.set(service, item);
            item.ready.connect((ready_item) => {
                if (_pending_items.get(service) != ready_item) return;

                _pending_items.remove(service);
                _items.set(service, ready_item);
                _items_store.append(ready_item);
                item_added(service);
            });
            item.vanished.connect((vanished_item) => {
                if (
                    _pending_items.get(service) == vanished_item ||
                    _items.get(service) == vanished_item
                ) {
                    on_item_unregister(service);
                }
            });
            // capturing item here would create a reference cycle
            item.setup.begin((obj, res) => {
                var setup_item = (TrayItem)obj;
                if (setup_item.setup.end(res)) return;
                if (_pending_items.get(service) != setup_item) return;

                _pending_items.remove(service);
            });
        }

        private void on_item_unregister(string unregistered) {
            var service = normalize_service(unregistered);
            var pending = _pending_items.lookup(service);
            if (pending != null) {
                pending.detach();
                _pending_items.remove(service);
                return;
            }
            var item = _items.lookup(service);
            if (item == null) {
                return;
            }
            uint pos;
            if (!_items_store.find(item, out pos)) return;
            item.detach();
            _items.remove(service);
            _items_store.remove(pos);
            item_removed(service);
        }

        /**
         * gets the TrayItem with the given item-id, or null if there is none.
         */
        public TrayItem? get_item(string item_id) {
            return _items.get(item_id);
        }
    }
}
