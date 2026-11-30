# ldap-scim-bridge 7.0.0

The bridge now speaks the SCIM user format of wire-server 5.35.0 and later.
If you map LDAP roles, upgrade wire-server first.

## Before upgrading

- With a `roles` entry under `mapping` in the bridge configuration, run
  wire-server 5.35.0 or later: older versions reject the roles this release
  sends. Without a `roles` mapping there is nothing to do.

## What's new

- Roles go to wire-server as SCIM objects (`[{"value": "member"}]`), as RFC
  7643 defines them, instead of bare strings. Users returned by wire-server
  are read in either form.

---

## Details

### Breaking

- Send SCIM `roles` as RFC 7643 objects and read both forms back, following
  hscim; requires wire-server 5.35.0 or later with a `roles` mapping:
  [#50](https://github.com/wireapp/ldap-scim-bridge/pull/50),
  [`2fdbcad`](https://github.com/wireapp/ldap-scim-bridge/commit/2fdbcadfcd76eccec2bd7829d50f5b47cbaccb0f)

### Build

- Built with GHC 9.10.3 against the hscim of current wire-server:
  [#50](https://github.com/wireapp/ldap-scim-bridge/pull/50)

Upgrading from a version before 6.0.0: read the
[6.0.0 release note](https://github.com/wireapp/ldap-scim-bridge/blob/v6.0.0/publication/release-note.md)
first.
