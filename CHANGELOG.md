
# Unreleased

- The online score id of a replay is read and written as 8 bytes from version `20140721` on, as 4
    bytes from version `20121008` on, and not at all before that, as osu! stores it. Older `.osr`
    files and `scores.db` files with older scores now parse instead of failing or misreading the
    scores that follow. Writing an online score id that the replay version cannot represent now
    returns `InvalidInput`.
- Added `Replay::target_practice_accuracy`, read and written when the "Target Practice" mod is
    enabled, so `scores.db` files with such scores stay aligned. This new field is a breaking change
    for code that builds a `Replay` with struct literal syntax.

# 0.2.1

- Added support for a beatmap breaking change in `20250107`, which changes `Double` to `Float`.

# 0.2

- Added support for osu! binary files from `20191106` up to at least `20201017`.
- Renamed `mysterious_int` to `user_permissions`.
- Removed the `Hash` and `PartialEq` impls on `Beatmap` that only took the beatmap hash and beatmap
    ID into account.
- Fields of `Replay` no longer change depending on features. Instead the `replay_data` field is
    always available, but is only `Some` when the `compression` feature is enabled. The
    `raw_replay_data` field is always available, instead.
- `PartialEq` is now implemented everywhere.
- Moved from `failure` to `std::error::Error`.
- Made the unintentionally exposed constants `BREAKING_CHANGE` and `DEFAULT_COMPRESSION_LEVEL`
    private.

# 0.1

- Support for reading and writing `osu!.db`, `collection.db`, `scores.db` and `*.osr` files.
- Support for osu! binary files up to at least `20181221`.
