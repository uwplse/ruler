mod byte {
    ruler::impl_bv!(8);

    fn check(left: &str, right: &str) -> Option<bool> {
        let left = Bv::instantiate(&left.parse().unwrap());
        let right = Bv::instantiate(&right.parse().unwrap());
        Bv::mba_equal(left.as_ref(), right.as_ref())
    }

    #[test]
    fn exact_fragment_and_fallback() {
        assert_eq!(
            check(
                "(* ?x ?y)",
                "(+ (* (& ?x ?y) (| ?x ?y)) (* (& ?x (~ ?y)) (& (~ ?x) ?y)))"
            ),
            Some(true)
        );
        assert_eq!(check("(-- ?x ?y)", "(-- ?y ?x)"), Some(false));
        assert_eq!(check("?x", "?y"), Some(false));
        assert_eq!(check("(~ (+ ?x 42))", "(-- 213 ?x)"), Some(true));
        for expr in [
            "(& ?x 42)",
            "(^ (+ ?x 1) ?x)",
            "(>> ?x 1)",
            "(<< ?x ?y)",
            "(+ (* ?x ?y) ?z)",
            "(* (* ?x ?x) (* (* ?x ?x) ?x))",
        ] {
            assert_eq!(check(expr, "?x"), None, "{}", expr);
        }
        assert!(matches!(
            Bv::validate(&"(<< ?x 1)".parse().unwrap(), &"(+ ?x ?x)".parse().unwrap()),
            ValidationResult::Valid
        ));
    }

    #[test]
    fn width_specific_identity() {
        let lhs = "(* 4 (* (* (& ?x ?y) (& ?x (~ ?y))) (* (& (~ ?x) ?y) (~ (| ?x ?y)))))";
        assert_eq!(check(lhs, "0"), Some(true));
    }
}

mod nine_bits {
    ruler::impl_bv!(9);

    #[test]
    fn first_failing_width() {
        let left = Bv::instantiate(
            &"(* 4 (* (* (& ?x ?y) (& ?x (~ ?y))) (* (& (~ ?x) ?y) (~ (| ?x ?y)))))"
                .parse()
                .unwrap(),
        );
        let right = Bv::instantiate(&"0".parse().unwrap());
        assert_eq!(Bv::mba_equal(left.as_ref(), right.as_ref()), Some(false));
    }
}

mod four_bits {
    ruler::impl_bv!(4);

    #[test]
    fn fingerprints_agree_with_full_truth_tables() {
        let variables = ["x".into(), "y".into()];
        let atoms = [
            "?x",
            "?y",
            "(& ?x ?y)",
            "(| ?y (~ ?x))",
            "(^ ?x ?y)",
            "(~ ?y)",
        ];
        let domain: Vec<_> = (0..16).flat_map(|x| (0..16).map(move |y| (x, y))).collect();
        let mut expressions: Vec<String> = atoms.iter().map(|s| s.to_string()).collect();
        for a in &atoms {
            for b in &atoms {
                expressions.push(format!("(* {} {})", a, b));
                expressions.push(format!("(+ (* {} {}) 3)", a, b));
                expressions.push(format!("(* 8 (* (* {} {}) (* {} {})))", a, a, b, b));
            }
        }
        let terms: Vec<_> = expressions
            .iter()
            .map(|s| Bv::instantiate(&s.parse().unwrap()))
            .collect();
        let truth: Vec<_> = terms
            .iter()
            .map(|t| Bv::mba_values(t.as_ref(), &variables, &domain))
            .collect();
        for (i, left) in terms.iter().enumerate() {
            for (j, right) in terms[..=i].iter().enumerate() {
                assert_eq!(
                    Bv::mba_equal(left.as_ref(), right.as_ref()),
                    Some(truth[i] == truth[j])
                );
            }
        }
    }
}

mod wide {
    ruler::impl_bv!(128);

    #[test]
    fn high_literal_bits_survive_evaluation() {
        let left = Bv::instantiate(&"(+ ?x 18446744073709551616)".parse().unwrap());
        let right = Bv::instantiate(&"?x".parse().unwrap());
        assert_eq!(Bv::mba_equal(left.as_ref(), right.as_ref()), Some(false));
    }
}
