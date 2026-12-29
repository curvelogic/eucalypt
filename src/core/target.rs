//! A target specification
use std::fmt;

/// A Target represents an entry point in eucalypt code.
///
/// Targets are defined by the `target` metadata key and the `:main`
/// metadata symbol which is a shortcut for `target: :main`.
///
/// As well as identifying entry points they can define output format
/// and documentation. `path` is the statically determined path within
/// eucalypt block structure where the target is found (and hence the
/// evaluand for entering at the target).
///
/// The default target (all blank) is used to represent the whole unit.
///
/// Two targets are equal when they are the same declaration: `has_checks`
/// and `requires_io` only tell the tester how to run it, so they take no part
/// in equality or hashing.
#[derive(Clone, Debug, Default)]
pub struct Target {
    /// Target name
    name: String,
    /// Documentation for target
    doc: String,
    /// Optionally default format for target
    format: Option<String>,
    /// Name components
    path: Vec<String>,
    /// Validations
    validations: Vec<String>,
    /// Whether the target's body carries test checks (a `RESULT`
    /// binding or an inline assertion operator), so the tester must
    /// run it for those checks to gate
    has_checks: bool,
    /// Whether the target's metadata has `requires-io: true`, so that the
    /// tester skips it when IO is not allowed
    requires_io: bool,
}

impl Target {
    /// Everything that identifies the target, which excludes `has_checks`
    /// and `requires_io`
    fn key(&self) -> (&str, &str, &Option<String>, &[String], &[String]) {
        (
            &self.name,
            &self.doc,
            &self.format,
            &self.path,
            &self.validations,
        )
    }
}

impl PartialEq for Target {
    fn eq(&self, other: &Self) -> bool {
        self.key() == other.key()
    }
}

impl Eq for Target {}

impl std::hash::Hash for Target {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.key().hash(state)
    }
}

impl fmt::Display for Target {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let format_str = match &self.format {
            Some(fstr) => format!("(as: {fstr}) "),
            None => "".to_string(),
        };

        let path_str = self.path.join(".");

        write!(f, "{} {}[path: {}]", self.name, format_str, path_str)
    }
}

impl Target {
    /// Create a Target from information in metadata
    pub fn new(
        name: String,
        doc: String,
        format: Option<String>,
        path: Vec<String>,
        validations: Vec<String>,
    ) -> Target {
        Target {
            name,
            doc,
            format,
            path,
            validations,
            has_checks: false,
            requires_io: false,
        }
    }

    /// Mark whether the target needs `--allow-io` to be tested
    pub fn with_requires_io(self, requires_io: bool) -> Self {
        Self {
            requires_io,
            ..self
        }
    }

    /// Whether the target needs `--allow-io` to be tested
    pub fn requires_io(&self) -> bool {
        self.requires_io
    }

    /// Mark whether the target's body carries test checks
    pub fn with_checks(self, has_checks: bool) -> Self {
        Self { has_checks, ..self }
    }

    /// Whether the target's body carries test checks (a `RESULT`
    /// binding or an inline assertion operator)
    pub fn has_checks(&self) -> bool {
        self.has_checks
    }

    /// Return name
    pub fn name(&self) -> &String {
        &self.name
    }

    /// Return documentation associated with the target
    pub fn doc(&self) -> &String {
        &self.doc
    }

    /// Return format
    pub fn format(&self) -> &Option<String> {
        &self.format
    }

    /// Path of the target within the source structure
    pub fn path(&self) -> &Vec<String> {
        &self.path
    }

    /// Validations to apply to the target in test mode
    pub fn validations(&self) -> &Vec<String> {
        &self.validations
    }

    /// Whether this is a benchmark target (name starts with `bench-`)
    pub fn is_benchmark(&self) -> bool {
        self.name.starts_with("bench-")
    }

    /// Return a version of the target where the path is
    pub fn under(&self, root: &str) -> Self {
        let mut path = vec![root.to_string()];
        path.extend(self.path.clone());
        Self {
            path,
            ..self.clone()
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::HashSet;

    /// `has_checks` describes a target's body, not which target it is
    #[test]
    fn has_checks_takes_no_part_in_identity() {
        let target = Target::new(
            "t".to_string(),
            String::new(),
            None,
            vec!["t".to_string()],
            vec![],
        );
        let checked = target.clone().with_checks(true);
        assert_eq!(target, checked);
        let set: HashSet<_> = [target, checked].into_iter().collect();
        assert_eq!(set.len(), 1);
    }
}
