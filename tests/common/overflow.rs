//! A program that overflows the native stack, for the crash report's tests.

/// A chain of type aliases, each nested deeply around the one before, which
/// together make a type too deep for the type checker's recursion.
///
/// That is itself a defect (eu-92f0m.15). If a test fails because this no
/// longer crashes, use another program that does.
pub fn stack_overflow_program() -> String {
    let (open, close) = ("[".repeat(900), "]".repeat(900));
    let mut aliases = format!("A0: \"{open}number{close}\"");
    for i in 1..2_000 {
        aliases.push_str(&format!(" A{i}: \"{open}A{}{close}\"", i - 1));
    }
    format!("{{ types: {{ {aliases} }} }}\n\n` {{ type: \"A1999\" }}\nr: 1\n")
}
