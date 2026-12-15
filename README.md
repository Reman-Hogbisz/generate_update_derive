# generate_update_derive

Derive `CreateUpdate` on a row model to generate a public patch type. For example, `Book` produces `UpdatableBook`. The macro omits `id`, `created_at`, and `updated_at` by default. Each remaining field becomes a public `Option<T>`, where `T` is the original field type.

## Choose a branch

| Git branch | Crate version | Backend | Integrations |
| --- | --- | --- | --- |
| `main` | 0.1.1 | Diesel 1.4 (legacy attributes) | Diesel and TypeScript required |
| `feat/diesel-1-optional` | 0.1.0 | Diesel 1 target, `db` off only | Disable defaults to avoid a broken database expansion |
| `feat/diesel-2.0.0` | 0.1.2 | Diesel 2 | Diesel and TypeScript required |
| `feat/diesel-2.0.0-optional` | 0.1.2 | Diesel 2 or plain Rust | `db` and `ts` on by default, `utoipa` opt-in |

This guide covers `feat/diesel-2.0.0-optional` (0.1.2). Select the branch explicitly because multiple branches share a version number.

## Build a patch

Add the following dependencies to `Cargo.toml`. Disable the default features to try the derive without Diesel or TypeScript.

```toml
[dependencies]
generate_update_derive = { git = "https://github.com/Reman-Hogbisz/generate_update_derive", branch = "feat/diesel-2.0.0-optional", default-features = false }
serde = { version = "1", features = ["derive"] }
```

Put the following in `src/lib.rs`. The expansion imports `crate::util::*` even without features. An empty module works here. If your crate already exposes `util` at its root, omit the empty module.

```rust
pub mod util {}

use generate_update_derive::CreateUpdate;
use serde::{Deserialize, Serialize};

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
        ..Default::default()
    };
    assert_eq!(rename.subtitle, None);

    let clear = UpdatableBook {
        subtitle: Some(None),
        ..Default::default()
    };
    assert_eq!(clear.title, None);
}
```

Run `cargo test` in the consumer. The generated type derives `Clone`, `Debug`, `Deserialize`, `Serialize`, `PartialEq`, and `Default`. A default patch sets every field to `None`.

## Nullable columns and JSON

With `db`, Diesel's `AsChangeset` uses `treat_none_as_null = false`. The generated `subtitle` field has type `Option<Option<String>>`.

| Rust value | Effect in a Diesel changeset |
| --- | --- |
| `None` | Leave the column unchanged |
| `Some(None)` | Write SQL `NULL` |
| `Some(Some("A field guide".into()))` | Write the new subtitle |

**JSON caveat.** With the generated Serde derives, both a missing key and an explicit JSON `null` deserialize to outer `None`. If an API must distinguish those requests, deserialize into a separate request type that tracks presence and construct the patch explicitly.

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

## Enable integrations

The default features are `db` and `ts`. To select individual features, keep `default-features = false` and add, for example, `features = ["db", "utoipa"]`. Add the corresponding libraries to the consuming crate.

- **Diesel** (`db`) adds `Insertable` and `AsChangeset` and imports `crate::db_connection::*` and `diesel::prelude::*`. Provide a root `db_connection` module and both model attributes below. The macro checks that `sql_path` contains a Rust path. Diesel uses `table_name` for the generated derives.
- **TypeScript** (`ts`) adds `#[derive(TS)]` and `#[ts(export)]`. Import `ts_rs::TS`. Override a generated field with `#[update_ts_type(type = "string | null")]` on the source field. The override is ignored when `ts` is off.
- **OpenAPI** (`utoipa`) adds `#[derive(utoipa::ToSchema)]`. Enable the relevant type support in the consumer's `utoipa` dependency.

For a Diesel model with a `crate::schema::books` table, use the following imports and attributes in the model module.

```rust
use crate::schema::books;

#[derive(CreateUpdate)]
#[diesel(table_name = books)]
#[sql_path(crate::schema::books)]
pub struct Book {
    pub id: i32,
    pub title: String,
    pub subtitle: Option<String>,
}
```

Use `diesel::update(books::table.find(id)).set(&patch)` with the Diesel prelude in scope. The caller selects the row separately.
