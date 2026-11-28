namespace AstalTray {
    [DBus (name="org.kde.StatusNotifierWatcher")]
    internal class StatusNotifierWatcher : Object {
        private GenericSet<string> _items = new GenericSet<string>(str_hash, str_equal);
        private uint noc_signal_id;
        private DBusConnection bus;

        public string[] RegisteredStatusNotifierItems {
            owned get {
                string[] items = {};
                _items.foreach((item) => items += item);
                return items;
            }
        }
        public bool IsStatusNotifierHostRegistered { get; default = true; }
        public int ProtocolVersion { get; default = 0; }

        public signal void StatusNotifierItemRegistered(string service);
        public signal void StatusNotifierItemUnregistered(string service);
        public signal void StatusNotifierHostRegistered();
        public signal void StatusNotifierHostUnregistered();

        construct {
            try {
                bus = Bus.get_sync(BusType.SESSION);
                noc_signal_id = bus.signal_subscribe(
                    null,
                    "org.freedesktop.DBus",
                    "NameOwnerChanged",
                    null,
                    null,
                    DBusSignalFlags.NONE,
                    (connection, sender_name, path, interface_name, signal_name, parameters) => {
                        string name = null;
                        string new_owner = null;
                        string old_owner = null;
                        parameters.get("(sss)", &name, &old_owner, &new_owner);
                        if (new_owner != "") return;

                        var prefix = name + "/";
                        string[] removed = {};
                        _items.foreach((item) => {
                            if (item.has_prefix(prefix)) removed += item;
                        });
                        foreach (var item in removed) {
                            _items.remove(item);
                            StatusNotifierItemUnregistered(item);
                        }
                    }
                );
            } catch (IOError e) {
                critical(e.message);
            }
        }

        public void RegisterStatusNotifierItem(
            string service,
            BusName sender
        ) throws DBusError, IOError {
            string busName;
            string path;
            if (service[0] == '/') {
                path = service;
                busName = sender;
            } else if (service.contains("/")) {
                var parts = service.split("/", 2);
                busName = parts[0];
                path = "/" + parts[1];
            } else {
                busName = service;
                path = "/StatusNotifierItem";
            }

            _items.add(busName + path);
            StatusNotifierItemRegistered(busName + path);
        }

        public void RegisterStatusNotifierHost(string service) throws DBusError, IOError {
            /* NOTE:
            usually the watcher should keep track of registered host
            but some tray applications do not register their trayitem properly
            when hosts register/deregister. This is fixed by setting isHostRegistered
            always to true, this also makes host handling logic unneccessary.
         */
        }

        ~StatusNotifierWatcher() {
            bus.signal_unsubscribe(noc_signal_id);
        }
    }
}
