# generate_update_derive

Derive `CreateUpdate` on a row model to generate a public patch type. For example, `Book` produces `UpdatableBook`. The macro omits `id`, `created_at`, and `updated_at` by default. Each remaining field becomes a public `Option<T>`, where `T` is the original field type.

## Choose a branch

| Git branch | Crate version | Backend | Integrations |
| --- | --- | --- | --- |
| `main` | 0.1.1 | Diesel 1.4 (legacy attributes) | Diesel and TypeScript required |
| `feat/diesel-1-optional` | 0.1.0 | Diesel 1 target, `db` off only | Disable defaults to avoid a broken database expansion |
| `feat/diesel-2.0.0` | 0.1.2 | Diesel 2 | Diesel and TypeScript required |
| `feat/diesel-2.0.0-optional` | 0.1.2 | Diesel 2 or plain Rust | `db` and `ts` on by default, `utoipa` opt-in |

This guide covers `main` (0.1.1). Select the branch explicitly because multiple branches share a version number.

## Build a patch

Add the following dependencies to `Cargo.toml` to use `main`. This example uses Diesel 1.4.8. Diesel 2.3.10 also accepts these legacy model attributes with deprecation warnings when its default compatibility support is enabled.

```toml
[dependencies]
generate_update_derive = { git = "https://github.com/Reman-Hogbisz/generate_update_derive", branch = "main" }
serde = { version = "1", features = ["derive"] }
ts-rs = "7"
diesel = "=1.4.8"
```

Put the example in `src/lib.rs`. The generated code imports `crate::util::*` and `crate::db_connection::*`. Reuse existing modules if present. The table declaration lets you compile the example without a database connection. Import `ts_rs::TS` and both Serde derives in the model module.

```rust
#[macro_use]
extern crate diesel;

pub mod util {}
pub mod db_connection {}

use generate_update_derive::CreateUpdate;
use serde::{Deserialize, Serialize};
use ts_rs::TS;

table! {
    books (id) {
        id -> Integer,
        title -> Text,
        subtitle -> Nullable<Text>,
    }
}

#[derive(CreateUpdate)]
#[table_name = "books"]
#[sql_path(crate::books)]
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

Run `cargo test` to exercise the example and export the generated TypeScript type. The patch derives `Clone`, `Debug`, `Deserialize`, `Serialize`, `PartialEq`, `Default`, `Insertable`, `AsChangeset` and `TS`. A default patch sets every field to `None`.

Supply both the table name and a Rust path in `#[sql_path(crate::books)]`. Use `diesel::update(books::table.find(id)).set(&patch)` with the Diesel prelude in scope.

## Nullable columns and JSON

Diesel's `AsChangeset` uses `treat_none_as_null = false`. The generated `subtitle` field has type `Option<Option<String>>`.

| Rust value | Effect in a Diesel changeset |
| --- | --- |
| `None` | Leave the column unchanged |
| `Some(None)` | Write SQL `NULL` |
| `Some(Some("A field guide".into()))` | Write the new subtitle |

**JSON caveat.** With the generated Serde derives, both a missing key and an explicit JSON `null` deserialize to outer `None`. If an API must distinguish those requests, deserialize into a separate request type that tracks presence and construct the patch explicitly.

## Choose the writable fields

Use one struct-level attribute to **replace** the default exclusion list. To let callers set only the product name, list all four fields to omit, including the three defaults.

```rust
table! {
    products (id) {
        id -> Integer,
        name -> Text,
    }
}

#[derive(CreateUpdate)]
#[table_name = "products"]
#[sql_path(crate::products)]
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
