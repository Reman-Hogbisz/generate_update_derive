# CreateUpdate

- Keep public examples self-contained. Use fictional data and omit consumer names, links, paths and business logic.
- Use the README’s branch table and examples for `main` (0.1.1).
- Provide both `crate::util` and `crate::db_connection`. Import the Serde derives and `ts_rs::TS`. Use `#[table_name = "books"]` and `#[sql_path(crate::books)]`.
- Use `#[update_ignored_fields(id, created_at, updated_at, internal_code)]` to replace the default exclusions. Include internal fields explicitly because the generated patch omits source field attributes.
- Run the README example with `cargo test` in the calling crate. Check `None` and `Some(None)` separately on nullable fields. Ordinary Serde deserialization maps both missing keys and JSON `null` to outer `None`.
