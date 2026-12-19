---
title: Apigen Design
authors: iphydf
first_proposed: 2026-12-13
last_revision: 2026-12-13
state: DRAFT
---

Generating bindings for a C library in many languages from the public headers
alone.

# Objective

Apigen reads the public headers of a C library and generates bindings for it.
We want everything in the bindings to follow from patterns in the API: types,
naming conventions, and structure. Apigen shouldn't know anything about the
library itself.

The goals are:

1.  Bindings as good as hand-written ones. We maintain generated code as much
    as hand-written code.
2.  No library knowledge in Apigen. If we renamed Tox to Tex in the headers,
    Apigen would generate the Tex bindings without a change.
3.  Consistent API standards. If a function breaks a pattern, Apigen won't
    be able to bind it, so we fix the API instead of adding an exception.
4.  Safe bindings in every language. Any mistake by the caller should return
    an error instead of crashing (only C may crash when misused).

Non-goals:

- Running at build time. The generated code is committed to each binding's
  repository, and nobody needs Apigen to build it.

# Background

Each language binding used to be written by hand. The hand-written bindings
are still useful: they are the quality bar the generated code has to meet, file
by file.

The headers already express a lot of what a binding needs. Typedefs name IDs
and units (`Tox_Friend_Number`, `Tox_Port`), `_Nullable` and `_Nonnull` mark
what can be NULL, array sizes give buffer lengths, and naming conventions
identify getters, callbacks, and errors. The rest sits in Apigen as Tox
knowledge for now, and we want to remove it.

# Requirements

Apigen must get everything from patterns in the API. In order of preference:

1.  Types: typedefs, qualifiers, and array sizes.
2.  Naming conventions that hold across the whole API: `_Err_` enums with an
    `OK` value, `_callback_` registrars, `_kill` and `_free`, `self_get_`,
    `MAX_..._LENGTH`. These are Apigen's rules for every library, not Tox
    knowledge.
3.  Structure: constructor parameters, parameter order, and enum values.

We only annotate the header when none of these can distinguish two cases, and
we keep those annotations rare. When a pattern is missing, we first try to add
one to the API, like a typedef or a better name.

We don't add:

- Configuration files, lookup tables, word lists, sidecar files, or flags that
  carry library knowledge. The names and layout of each binding should come
  from the library's name and API.
- Spelling facts. We don't respell C names: `SENDQ` becomes `Sendq`. A
  spelling like `DHT` or `IPv4` comes from the headers, never from Apigen.
- Tooling to track or report facts, because we want to remove facts by moving
  them into the API instead.

We enforce these patterns as rules: `apigen --check` reports headers that
don't follow them, and c-toxcore runs this check in its tests.

# Design Ideas

Apigen runs in three steps:

1.  Parse the headers with Cimple.
2.  Build a semantic model of the API containing resources (the instance,
    handles, and ID-based objects) along with their methods, properties,
    events, errors, enums, IDs, and units.
3.  Generate each language from the model. A language backend should read only
    the model, and never inspect C names to figure out what something is.

Inference for all backends lives in `Apigen.Knowledge` and ends up in the
model. It records where each piece of knowledge comes from: typedefs, naming
rules, structure, or facts.

Some of what Apigen knows is still specific to Tox. All of it is temporary:

- `Apigen/Facts.hs` holds facts we can't infer from the headers yet (each entry
  notes the header change needed to remove it).
- `Apigen/Tox.hs` holds the repository layout of the Tox bindings.
- Some backends have tables of their own, like module or package names.
- Some rules still guess from words in names.

We shrink these by changing the API to express the same thing, not by moving
the knowledge into configuration files.

If no type, name, or structure can express something, a comment in the header
will annotate it for Apigen to parse. We don't do this yet. Once we do, the
remaining facts will move into these annotations, along with words that a
binding should write as initialisms (`DHT`, `IPv4`).

We use two tests to keep Apigen generic: one runs a small synthetic library
through every backend, and a lint counts Tox words in backend string literals
so that count can only go down.

# Alternatives Considered

## Doing nothing

We keep writing each binding by hand. That means thousands of lines in every
language, all of which have to stay coherent and correct as the API changes.

## Configuration per binding

Each binding repository could describe its own names and layout. That would
only move the library knowledge elsewhere, and goal 2 is about not having it.
