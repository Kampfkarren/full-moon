use full_moon::ast::LuaVersion;

// These operators only exist in Lua 5.3+. When full-moon is compiled with support for multiple versions,
// using them in a version without them should be a parse error, rather than a panic.
fn assert_bitwise_operators_error(lua_version: LuaVersion) {
    for operator in ["&", "|", "~", "<<", ">>"] {
        for source in [
            format!("local x = a {operator} b"),
            // Lower precedence than the bitwise operators
            format!("local x = a == b {operator} c"),
            // Higher precedence than the bitwise operators
            format!("local x = a + b {operator} c"),
            format!("call(a {operator} b)"),
        ] {
            let result = full_moon::parse_fallible(&source, lua_version);
            assert!(
                !result.errors().is_empty(),
                "expected an error when parsing `{source}`"
            );
        }
    }
}

#[test]
fn test_bitwise_operators_lua51() {
    assert_bitwise_operators_error(LuaVersion::lua51());
}

#[test]
#[cfg(feature = "luau")]
fn test_bitwise_operators_luau() {
    assert_bitwise_operators_error(LuaVersion::luau());
}

#[test]
#[cfg(feature = "luajit")]
fn test_bitwise_operators_luajit() {
    assert_bitwise_operators_error(LuaVersion::luajit());
}
