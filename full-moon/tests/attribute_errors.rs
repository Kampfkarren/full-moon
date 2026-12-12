#[test]
fn malformed_luau_attributes_return_an_error() {
    for source in ["@$", "@"] {
        let result = full_moon::parse(source);
        assert!(
            result.is_err(),
            "expected a parse error for {source:?}, got {:?}",
            result.map(|_| ())
        );
    }
}
