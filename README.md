# generate_update_derive

Derive `CreateUpdate` on a row model to generate a public patch type. For example, `Book` produces `UpdatableBook`. The macro omits `id`, `created_at`, and `updated_at` by default. Each remaining field becomes a public `Option<T>`, where `T` is the original field type.

## Choose a branch

| Git branch | Crate version | Backend | Integrations |
| --- | --- | --- | --- |
| `main` | 0.1.1 | Diesel 1.4 (legacy attributes) | Diesel and TypeScript required |
| `feat/diesel-1-optional` | 0.1.0 | Diesel 1 target, `db` off only | Disable defaults to avoid a broken database expansion |
| `feat/diesel-2.0.0` | 0.1.2 | Diesel 2 | Diesel and TypeScript required |
| `feat/diesel-2.0.0-optional` | 0.1.2 | Diesel 2 or plain Rust | `db` and `ts` on by default, `utoipa` opt-in |

This guide covers `feat/diesel-1-optional` (0.1.0). Select the branch explicitly because multiple branches share a version number.

**Disable default features on this dependency.** The default `db` mode checks for `#[table_name = "books"]` and `#[sql_path(crate::books)]` but emits a derive on an import, causing Rust error `E0774`. Use the configuration below for Rust patches with TypeScript export. To use Diesel changesets, choose `main` for Diesel 1.4 or a Diesel 2 branch.

## Build a patch

Add the following dependencies to `Cargo.toml` to use `feat/diesel-1-optional`. This branch always generates TypeScript bindings.

```toml
[dependencies]
generate_update_derive = { git = "https://github.com/Reman-Hogbisz/generate_update_derive", branch = "feat/diesel-1-optional", default-features = false }
serde = { version = "1", features = ["derive"] }
ts-rs = "7"
```

Put the example in `src/lib.rs`. The generated code imports `crate::util::*`. Reuse existing modules if present. Import `ts_rs::TS` and both Serde derives in the model module.

```rust
pub mod util {}

use generate_update_derive::CreateUpdate;
use serde::{Deserialize, Serialize};
use ts_rs::TS;

#[derive(CreateUpdate)]
pub struct Book {
    pub id: i32,
    pub title: String,
    pub subtitle: Option<String>,
}

#[test]
fn patch_book() {
    let rename = UpdatableBook {
        title: Some("The Orchard".into()),
        subtitle: None,
    };
    assert_eq!(rename.subtitle, None);

    let clear = UpdatableBook {
        subtitle: Some(None),
        title: None,
    };
    assert_eq!(clear.title, None);
}
```

Run `cargo test` to exercise the example and export the generated TypeScript type. The patch derives `Clone`, `Debug`, `Deserialize`, `Serialize`, `PartialEq` and `TS`. Supply every field explicitly because this branch omits `Default`.

The generated `subtitle` has type `Option<Option<String>>`. In Rust, `Some(None)` can express a request to clear the subtitle. **JSON caveat.** With the generated Serde derives, both a missing key and an explicit JSON `null` deserialize to outer `None`. If an API must distinguish those requests, deserialize into a separate request type that tracks presence and construct the patch explicitly.

## Choose the writable fields

Use one struct-level attribute to **replace** the default exclusion list. To let callers set only the product name, list all four fields to omit, including the three defaults.

```rust
#[derive(CreateUpdate)]
#[update_ignored_fields(id, created_at, updated_at, internal_code)]
pub struct Product {
    pub id: i32,
    pub name: String,
    pub internal_code: String,
    pub created_at: i64,
    pub updated_at: i64,
}
```

The list accepts identifiers or string literals. An empty list keeps every field. Unknown names are silently ignored, so check the generated patch when renaming a field. Use a concrete struct with named fields. The macro does not copy generic parameters or ordinary field attributes such as `#[serde(skip)]`. Explicitly exclude internal fields that callers must never set.
