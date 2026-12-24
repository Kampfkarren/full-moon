//! Line breaks inside of strings. Written inline, as `\r` does not survive
//! in source.lua files because of .gitattributes.

use full_moon::{ast::LuaVersion, parse_fallible};
use pretty_assertions::assert_eq;

fn assert_passes(code: &str, lua_version: LuaVersion) {
    let result = parse_fallible(code, lua_version);
    assert!(
        result.errors().is_empty(),
        "{code:?} did not parse: {:?}",
        result.errors()
    );
    assert_eq!(result.ast().to_string(), code);
}

fn assert_fails(code: &str, lua_version: LuaVersion) {
    assert!(
        !parse_fallible(code, lua_version).errors().is_empty(),
        "{code:?} should not parse"
    );
}

#[test]
fn test_escaped_line_break() {
    assert_passes("return 'a\\\nb'", LuaVersion::lua51());
    assert_passes("return 'a\\\r\nb'", LuaVersion::lua51());
}

#[test]
fn test_line_break_after_other_escape() {
    assert_fails("return 'a\\tb\nc'", LuaVersion::lua51());
    assert_fails("return 'a\\\n\nb'", LuaVersion::lua51());
}

#[test]
#[cfg(any(feature = "lua52", feature = "luajit", feature = "luau"))]
fn test_z_escape() {
    let lua_versions = [
        #[cfg(feature = "lua52")]
        LuaVersion::lua52(),
        #[cfg(feature = "luajit")]
        LuaVersion::luajit(),
        #[cfg(feature = "luau")]
        LuaVersion::luau(),
    ];

    for lua_version in lua_versions {
        assert_passes("return 'a\\zb'", lua_version);
        assert_passes("return 'a\\z'", lua_version);
        assert_passes("return 'a\\z\r\n\tb'", lua_version);
        assert_passes("return 'a\\z\n\n \n  b'", lua_version);

        assert_fails("return 'a\\zb\nc'", lua_version);
        assert_fails("return 'a\\tb\nc'", lua_version);
    }
}

#[test]
#[cfg(feature = "luau")]
fn test_interpolated_strings() {
    assert_passes("return `a\\\r\nb`", LuaVersion::luau());
    assert_passes("return `a\\z\r\n\t{b}`", LuaVersion::luau());
    assert_passes("return `a\\z\n\n \n  b`", LuaVersion::luau());
    assert_passes("return `a\\z`", LuaVersion::luau());

    assert_fails("return `a\\zb\nc`", LuaVersion::luau());
    assert_fails("return `a\\tb\nc`", LuaVersion::luau());
}
