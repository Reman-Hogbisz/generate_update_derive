# CreateUpdate

- Keep public examples self-contained. Use fictional data and omit consumer names, links, paths and business logic.
- Use the README’s branch table and examples for `feat/diesel-1-optional` (0.1.0).
- Use `default-features = false` to avoid the broken `db` expansion. Expose `crate::util`, import Serde and `ts_rs::TS`, and initialize every patch field explicitly. This version has no `Default`.
- Use `#[update_ignored_fields(id, created_at, updated_at, internal_code)]` to replace the default exclusions. Include internal fields explicitly because the generated patch omits source field attributes.
- Run the README example with `cargo test` in the calling crate. Check `None` and `Some(None)` separately on nullable fields. Ordinary Serde deserialization maps both missing keys and JSON `null` to outer `None`.
