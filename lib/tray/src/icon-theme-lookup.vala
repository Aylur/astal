namespace AstalTray {
    // The IconThemePath is not necessarily a full icon theme, so it is
    // searched recursively for any file with a matching basename.
    internal class IconThemeIndex {
        private static HashTable<string, unowned IconThemeIndex>? cache;

        public static IconThemeIndex get_for_path(string theme_path) {
            if (cache == null) {
                cache = new HashTable<string, unowned IconThemeIndex>(str_hash, str_equal);
            }
            unowned IconThemeIndex? cached = cache.get(theme_path);
            if (cached != null) return cached;

            var index = new IconThemeIndex(theme_path);
            cache.set(theme_path, index);
            return index;
        }

        public string theme_path { get; private set; }

        private HashTable<string, string> icons;
        private HashTable<string, uint64?> dir_mtimes;

        private IconThemeIndex(string theme_path) {
            this.theme_path = theme_path;
            scan();
        }

        ~IconThemeIndex() {
            if (cache != null && cache.get(theme_path) == this) {
                cache.remove(theme_path);
            }
        }

        public string? lookup(string icon_name) {
            var path = icons.get(icon_name);
            if (path != null && FileUtils.test(path, FileTest.EXISTS)) return path;

            if (!dirs_changed()) return null;

            scan();
            return icons.get(icon_name);
        }

        private void scan() {
            icons = new HashTable<string, string>(str_hash, str_equal);
            dir_mtimes = new HashTable<string, uint64?>(str_hash, str_equal);
            var visited = new GenericSet<string>(str_hash, str_equal);
            scan_dir(File.new_for_path(theme_path), visited);
        }

        private const string MTIME_ATTRIBUTES = "time::modified,time::modified-usec";

        private static uint64 mtime_of(FileInfo info) {
            uint64 sec = info.get_attribute_uint64(FileAttribute.TIME_MODIFIED);
            uint64 usec = info.get_attribute_uint32(FileAttribute.TIME_MODIFIED_USEC);
            return sec * 1000000 + usec;
        }

        private void scan_dir(File dir, GenericSet<string> visited) {
            try {
                var dir_info = dir.query_info(
                    "id::file," + MTIME_ATTRIBUTES,
                    FileQueryInfoFlags.NONE
                );
                var id = dir_info.get_attribute_string(FileAttribute.ID_FILE);
                if (id != null) {
                    if (visited.contains(id)) return;
                    visited.add(id);
                }
                dir_mtimes.set(dir.get_path(), mtime_of(dir_info));

                var children = dir.enumerate_children(
                    FileAttribute.STANDARD_NAME + "," + FileAttribute.STANDARD_TYPE,
                    FileQueryInfoFlags.NONE
                );

                FileInfo? info;
                while ((info = children.next_file()) != null) {
                    var name = info.get_name();
                    var child = dir.get_child(name);

                    if (info.get_file_type() == FileType.DIRECTORY) {
                        scan_dir(child, visited);
                        continue;
                    }

                    int dot_index = name.last_index_of(".");
                    var basename = dot_index != -1 ? name.substring(0, dot_index) : name;
                    if (!icons.contains(basename)) icons.set(basename, child.get_path());
                }
            } catch (Error err) {
                // silently ignore
            }
        }

        private bool dirs_changed() {
            var root = File.new_for_path(theme_path);
            if (!dir_mtimes.contains(root.get_path())) {
                return root.query_exists();
            }

            bool changed = false;
            dir_mtimes.foreach((path, mtime) => {
                if (changed) return;
                try {
                    var dir = File.new_for_path(path);
                    var info = dir.query_info(MTIME_ATTRIBUTES, FileQueryInfoFlags.NONE);
                    if (mtime_of(info) != (uint64)mtime) changed = true;
                } catch (Error err) {
                    changed = true;
                }
            });
            return changed;
        }
    }
}
