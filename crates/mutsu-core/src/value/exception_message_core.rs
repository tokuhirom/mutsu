//! The `.message` of the core exceptions a program builds itself
//! (`X::Anon::Augment.new(package-kind => 'class').message`, #23144): a thrown
//! one mostly carries the text its throw site made. The `X::Syntax` classes
//! have their own table (`exception_message_syntax`).

use super::exception_message::{
    attr_str, attr_str_or, defined_attr, format_exception_message, type_check_detail,
    type_check_detail_or_itself, type_check_sides,
};
use crate::value::error_typed::{OMITTED_OPTIONAL_NOTE, invalid_concreteness_message};
use crate::value::types::what_type_name;
use crate::value::{ArrayKind, AttrMap, Value, ValueView};
use crate::word_wrap::naive_word_wrap;

/// Each message whose text only fills attributes in: the class, whether
/// rakudo word-wraps the text, and the text ([`fill`] reads it). Sorted by
/// class.
const TEMPLATES: &[(&str, bool, &str)] = &[
    (
        "X::Anon::Augment",
        false,
        "Cannot augment anonymous {package-kind}",
    ),
    (
        "X::Anon::Multi",
        false,
        "An anonymous {routine-type|routine} may not take a {multiness} declarator",
    ),
    (
        "X::ArrayShapeMismatch",
        false,
        "Cannot {action|assign} an array of shape {source-shape} to an array of shape {target-shape}",
    ),
    (
        "X::Assignment::ArrayShapeMismatch",
        false,
        "Cannot {action|assign} an array of shape {source-shape} to an array of shape {target-shape}",
    ),
    (
        "X::Assignment::RO::Comp",
        false,
        "Cannot assign to readonly variable {variable}",
    ),
    (
        "X::Assignment::ToShaped",
        false,
        "Assignment to array with shape {shape} must provide structured data",
    ),
    (
        "X::Attribute::NoPackage",
        false,
        "You cannot declare attribute '{name}' here; maybe you'd like a class or a role?",
    ),
    (
        "X::Attribute::Package",
        false,
        "A {package-kind} cannot have attributes, but you tried to declare '{name}'",
    ),
    (
        "X::Attribute::Regex",
        true,
        "Attribute '{symbol}' not available inside of a regex, since regexes are methods on the Cursor class. Consider storing the attribute in a lexical, and using that in the regex.",
    ),
    (
        "X::Attribute::Scope::Package",
        false,
        "Cannot use {scope}-scoped attribute in {disallowed}[[allowed|, only {allowed}]].",
    ),
    (
        "X::Attribute::Undeclared",
        false,
        "Attribute {symbol} not declared in {package-kind} {package-name}",
    ),
    (
        "X::Augment::NoSuchType",
        false,
        "You tried to augment {package-kind} {package}, but it does not exist",
    ),
    (
        "X::Backslash::NonVariableDollar",
        false,
        "Non-variable $ must be backslashed",
    ),
    (
        "X::Backslash::UnrecognizedSequence",
        false,
        "Unrecognized backslash sequence: '\\{sequence}'[[suggestion|. Did you mean {suggestion}?]]",
    ),
    (
        "X::Bind::NativeType",
        false,
        "Cannot bind to natively typed variable '{name}'; use assignment instead",
    ),
    ("X::Bind::Slice", false, "Cannot bind to {type:type} slice"),
    (
        "X::Bind::ZenSlice",
        false,
        "Cannot bind to {type:type} zen slice",
    ),
    (
        "X::Buf::Pack",
        false,
        "Unrecognized directive '{directive}'",
    ),
    (
        "X::Buf::Pack::NonASCII",
        false,
        "non-ASCII character '{char}' while processing an 'A' template in pack",
    ),
    (
        "X::Caller::NotDynamic",
        false,
        "Cannot access '{symbol}' through CALLER, because it is not declared as dynamic",
    ),
    (
        "X::Cannot::Capture",
        false,
        "Cannot unpack or Capture `{what:gist}`.\nTo create a Capture, add parentheses: \\(...)\nIf unpacking in a signature, perhaps you needlessly used parentheses? -> ($x) {{} vs. -> $x {{}\nor missed `:` in signature unpacking? -> &c:(Int) {{}",
    ),
    (
        "X::Cannot::Map",
        false,
        "Cannot map a {what|(<unknown type>)} using {using|(<an unknown expression>)}[[suggestion|\n{suggestion}]]",
    ),
    (
        "X::Cannot::New",
        false,
        "Cannot make a {class:type|Mu} object using .new",
    ),
    (
        "X::Channel::ReceiveOnClosed",
        false,
        "Cannot receive a message on a closed channel",
    ),
    (
        "X::Channel::SendOnClosed",
        false,
        "Cannot send a message on a closed channel",
    ),
    (
        "X::Coerce",
        false,
        "from '{from-type:type|Mu}' into '{target-type:type|Mu}'",
    ),
    (
        "X::Comp::Trait::NotOnNative",
        false,
        "Can't use trait '{type} {subtype}' on a native[[native| {native}]].",
    ),
    (
        "X::Comp::Trait::Unknown",
        false,
        "Can't use unknown trait '{type|unknown type}' -> '{subtype|unknown subtype}' in {declaring} declaration.",
    ),
    (
        "X::Comp::WheneverOutOfScope",
        false,
        "Cannot have a 'whenever' block outside the scope of a 'supply' or 'react' block",
    ),
    (
        "X::Composition::NotComposable",
        false,
        "{composer:type} is not composable, so {target-name} cannot compose it",
    ),
    (
        "X::Constructor::BadType",
        true,
        "Class '{type:type|Mu}' is insufficiently type-like to be instantiated. Did you mean 'class'?",
    ),
    (
        "X::Constructor::Positional",
        false,
        "Default constructor for '{type:type}' only takes named arguments",
    ),
    ("X::ControlFlow", false, "{illegal} without {enclosing}"),
    (
        "X::DateTime::InvalidDeltaUnit",
        false,
        "Cannot use unit {unit} with Date.delta",
    ),
    (
        "X::DateTime::TimezoneClash",
        false,
        "DateTime.new(Str): :timezone argument not allowed with a timestamp offset",
    ),
    (
        "X::Declaration::OurScopeInRole",
        false,
        "Cannot declare our-scoped {declaration} inside of a role\n(the scope inside of a role is generic, so there is no unambiguous\npackage to install the symbol in)",
    ),
    (
        "X::Declaration::Scope",
        false,
        "Cannot use '{scope}' with {declaration} declaration",
    ),
    (
        "X::Declaration::Scope::Multi",
        false,
        "Cannot use '{scope}' with individual multi candidates. Please declare an {scope}-scoped proto instead",
    ),
    (
        "X::Delete",
        false,
        "Cannot delete from {target|this left-hand side}",
    ),
    (
        "X::Does::TypeObject",
        false,
        "Cannot use 'does' operator on a type object {type:type|Mu}.[[nameds|\nAdditional named parameters: {nameds:raku}.]]",
    ),
    (
        "X::Dynamic::NotFound",
        false,
        "Dynamic variable {name} not found",
    ),
    (
        "X::Dynamic::Package",
        true,
        "Dynamic variables cannot have package-like names (with '::'), so '{symbol}' is not allowed.",
    ),
    (
        "X::Dynamic::Postdeclaration",
        true,
        "Illegal post-declaration of dynamic variable '{symbol}'. Earlier access must be written as 'CALLERS::<{symbol}>' if that's what you meant.",
    ),
    (
        "X::EXPORTHOW::Conflict",
        false,
        "'EXPORTHOW::{directive}::{declarator}' conflicts with an existing meta-object imported into this lexical scope",
    ),
    (
        "X::EXPORTHOW::InvalidDirective",
        false,
        "Unknown EXPORTHOW directive '{directive}' encountered during import",
    ),
    (
        "X::EXPORTHOW::NothingToSupersede",
        false,
        "There is no package declarator '{declarator}' to supersede",
    ),
    (
        "X::Encoding::AlreadyRegistered",
        false,
        "An encoding with name '{name}' has already been registered",
    ),
    (
        "X::Encoding::Unknown",
        false,
        "Unknown string encoding '{name}'",
    ),
    (
        "X::Enum::NoValue",
        false,
        "No value '{value}' found in enum {type:type}",
    ),
    (
        "X::Eval::NoSuchLang",
        false,
        "No compiler available for language '{lang}'",
    ),
    (
        "X::Exhausted",
        false,
        "Could not create another {what}[[reason| because of: {reason}]]",
    ),
    (
        "X::Experimental",
        false,
        "Use of {feature} is experimental; please 'use experimental :{use};'",
    ),
    (
        "X::Export::NameClash",
        false,
        "A symbol '{symbol}' has already been exported",
    ),
    (
        "X::HyperOp::NonDWIM",
        false,
        "Lists on either side of non-dwimmy hyperop of {operator} are not of the same length[[recursing| while recursing]]\nleft: {left-elems} elements, right: {right-elems} elements",
    ),
    (
        "X::HyperWhatever::Multiple",
        false,
        "Multiple HyperWhatevers and Whatevers may not be used together",
    ),
    (
        "X::IO::BinaryAndEncoding",
        false,
        "Cannot open a handle in binary mode (:bin) and also specify an encoding",
    ),
    (
        "X::IO::BinaryMode",
        false,
        "Cannot do '{trying}' on a handle in binary mode",
    ),
    (
        "X::IO::Chdir",
        false,
        "Failed to change the working directory to '{path}': {os-error}",
    ),
    (
        "X::IO::Chown",
        false,
        "Failed to change owner of '{path}' to {uid}/{gid}: {os-error}",
    ),
    (
        "X::IO::Copy",
        false,
        "Failed to copy '{from}' to '{to}': {os-error}",
    ),
    (
        "X::IO::Cwd",
        false,
        "Failed to get the working directory: {os-error}",
    ),
    (
        "X::IO::Dir",
        false,
        "Failed to get the directory contents of '{path}': {os-error}",
    ),
    (
        "X::IO::Directory",
        false,
        "'{path}' is a directory, cannot do '.{trying}' on a directory[[use|, try '{use}()' instead]]",
    ),
    (
        "X::IO::DoesNotExist",
        false,
        "Failed to find '{path}' while trying to do '.{trying}'",
    ),
    ("X::IO::Flush", false, "Cannot flush handle: {os-error}"),
    (
        "X::IO::Link",
        false,
        "Failed to create link called '{name}' on target '{target}': {os-error}",
    ),
    (
        "X::IO::Lock",
        false,
        "Could not obtain {lock-type} lock: {os-error}",
    ),
    (
        "X::IO::Move",
        false,
        "Failed to move '{from}' to '{to}': {os-error}",
    ),
    (
        "X::IO::NotAFile",
        false,
        "'{path}' is not a regular file while trying to do '.{trying}'",
    ),
    (
        "X::IO::Null",
        false,
        "Cannot use null character (U+0000) as part of the path",
    ),
    (
        "X::IO::Rename",
        false,
        "Failed to rename '{from}' to '{to}': {os-error}",
    ),
    (
        "X::IO::Rmdir",
        false,
        "Failed to remove the directory '{path}': {os-error}",
    ),
    (
        "X::IO::Symlink",
        false,
        "Failed to create symlink called '{name}' on target '{target}': {os-error}",
    ),
    (
        "X::IO::Unknown",
        false,
        "Unknown IO error trying '{trying}'",
    ),
    (
        "X::IO::Unlink",
        false,
        "Failed to remove the file '{path}': {os-error}",
    ),
    (
        "X::IllegalDimensionInShape",
        false,
        "Illegal dimension in shape: {dim}. All dimensions must be integers bigger than 0",
    ),
    (
        "X::IllegalOnFixedDimensionArray",
        false,
        "Cannot {operation} a fixed-dimension array",
    ),
    (
        "X::Import::MissingSymbols",
        false,
        "Trying to import from '{from}', but the following symbols are missing: {missing:commas}",
    ),
    (
        "X::Import::NoSuchTag",
        false,
        "Error while importing from '{source-package}': no such tag '{tag}'",
    ),
    (
        "X::Import::Positional",
        true,
        "Error while importing from '{source-package}': no EXPORT sub was provided by that distribution, but you appear to have provided a positional argument in the 'use' statement. Maybe the 'use' statement was not terminated?",
    ),
    (
        "X::Inheritance::NotComposed",
        false,
        "'{child-name}' cannot inherit from '{parent-name}' because '{parent-name}' isn't composed yet (maybe it is stubbed)",
    ),
    (
        "X::Inheritance::SelfInherit",
        false,
        "'{name}' cannot inherit from itself.",
    ),
    (
        "X::Inheritance::Unsupported",
        false,
        "{parent:type} does not support inheritance, so {child-typename} cannot inherit from it",
    ),
    (
        "X::Invalid::ComputedValue",
        false,
        "{name}[[method| on {method}]] computed to {value}, which cannot be used[[reason| because {reason}]]",
    ),
    (
        "X::Invalid::Value",
        false,
        "Invalid value '{value}' for :{name} on method {method}",
    ),
    (
        "X::InvalidType",
        true,
        "Invalid typename '{typename}'[[suggestions|. Did you mean {suggestions:quoted}?]]",
    ),
    (
        "X::InvalidTypeSmiley",
        false,
        "Invalid type smiley ':{name}' used, only ':D', ':U' and ':_' are allowed",
    ),
    ("X::Ism::Unknown", false, "The '{name}' ism is unknown."),
    (
        "X::Item",
        false,
        "Cannot index {aggregate:type} with {index}",
    ),
    (
        "X::Language::IncompatRevisions",
        false,
        "Type object {type-a:type} of {lang-rev-a|6.c} is not compatible with {type-b:type} of {lang-rev-b|6.c}",
    ),
    (
        "X::Language::ModRequired",
        false,
        "Raku {version} requires {modifier} modifier",
    ),
    (
        "X::Language::TooLate",
        false,
        "Too late to switch language version. Must be used as the very first statement.",
    ),
    (
        "X::Language::Unsupported",
        false,
        "No compiler available for Raku {version}",
    ),
    (
        "X::LibEmpty",
        false,
        "Repository specification can not be an empty string.  Did you mean 'use lib \".\"' ?",
    ),
    (
        "X::LibNone",
        false,
        "Must specify at least one repository.  Did you mean 'use lib \"lib\"' ?",
    ),
    (
        "X::Lock::Async::NotLocked",
        false,
        "Cannot unlock a Lock::Async that is not currently locked",
    ),
    (
        "X::Lock::ConditionVariable::Duplicate",
        false,
        "Lock already has a condition variable",
    ),
    (
        "X::Lock::ConditionVariable::New",
        false,
        "Cannot directly create a ConditionVariable; use the 'condition' method on a lock",
    ),
    (
        "X::Lock::ConditionVariable::NoMutex",
        false,
        "Can only wait on a condition variable when holding mutex",
    ),
    (
        "X::Lock::ConditionVariable::WrongThread",
        false,
        "Can only call wait on the thread which holds the mutex",
    ),
    (
        "X::Lock::Unlock::NoMutex",
        false,
        "Attempt to unlock mutex not held yet",
    ),
    (
        "X::Lock::Unlock::WrongThread",
        false,
        "Attempt to unlock mutex by thread not holding it",
    ),
    (
        "X::Make::MatchRequired",
        false,
        "The make function expects $/ to contain a Match, but it contains {got:type|Nil}",
    ),
    (
        "X::Method::Duplicate",
        false,
        "Package '{typename}' already has a {method-type} '{method}' (did you mean to declare a multi method?)",
    ),
    (
        "X::Method::InvalidQualifier",
        false,
        "Cannot dispatch to method {method} on {qualifier-type:type} because it is not inherited or done by {invocant:type}",
    ),
    (
        "X::Method::Private::Permission",
        true,
        "Cannot call private method '{method}' on package '{source-package}' because it does not trust the '{calling-package}' package.",
    ),
    (
        "X::Method::Private::Unqualified",
        true,
        "Calling private method '{method}' must be fully qualified with the package containing that private method.",
    ),
    (
        "X::Mixin::NotComposable",
        false,
        "Cannot mix in non-composable type {rolish:type} into object of type {target:type}",
    ),
    (
        "X::MultipleTypeSmiley",
        false,
        "Multiple type smileys cannot be used, did you forget a ':' somewhere?",
    ),
    (
        "X::MustBeParametric",
        false,
        "{type:type} *must* be parameterized",
    ),
    (
        "X::NQP::NotFound",
        false,
        "Could not find nqp::{op}, did you forget 'use nqp;' ?",
    ),
    (
        "X::NYI::BigInt",
        false,
        "Big integer {big} not yet supported on {side|right}hand side of '{op}' operator",
    ),
    (
        "X::NoCoreRevision",
        false,
        "No CORE for language revision {lang-rev}",
    ),
    (
        "X::NoDispatcher",
        false,
        "{redispatcher} is not in the dynamic scope of a dispatcher",
    ),
    ("X::NoSuchSymbol", false, "No such symbol '{symbol}'"),
    (
        "X::NoZeroArgMeaning",
        false,
        "No zero-argument meaning for: {name}",
    ),
    (
        "X::Nominalizable::NoKind",
        false,
        "Metamodel::ClassHOW does not declare 'nominalizable_kind' method",
    ),
    (
        "X::NotEnoughDimensions",
        false,
        "Cannot {operation} a {needed-dimensions} dimension {aggregate|array} with only {got-dimensions} dimensions",
    ),
    (
        "X::NotFoundInRepository",
        false,
        "Could not find {file} in:\n    {repos:lines}",
    ),
    (
        "X::NotParametric",
        false,
        "{type:type} cannot be parameterized",
    ),
    (
        "X::Numeric::CannotConvert",
        false,
        "Cannot convert {source:name} to {target:name}[[reason|: {reason}]]",
    ),
    (
        "X::Numeric::DivideByZero",
        false,
        "Attempt to divide[[numerator| {numerator}]] by zero[[using| using {using}]][[details| {details}]]",
    ),
    ("X::Numeric::Overflow", false, "Numeric overflow"),
    (
        "X::Numeric::Real",
        false,
        "Cannot convert {source} to {target:name}[[reason|: {reason}]]",
    ),
    ("X::Numeric::Underflow", false, "Numeric underflow"),
    (
        "X::Numeric::Uninitialized",
        false,
        "Use of uninitialized value of type {type:type|Numeric} in numeric context",
    ),
    (
        "X::Package::SameNameAsEnclosing",
        true,
        "Declaring {kind} '{name}' inside an enclosing {enclosing-kind} of the same name silently replaces the {enclosing-kind} in the outer stash. This is legacy behavior specific to Raku 6.d and earlier; in Raku 6.e the same pattern installs the {kind} as a nested package instead. Rewrite as 'unit {kind} {name};' in its own file (or otherwise avoid the {enclosing-kind}+same-named-{kind} collision) to work the same way on either revision.",
    ),
    (
        "X::Package::Stubbed",
        false,
        "The following packages were stubbed but not defined:\n    {packages:lines}",
    ),
    (
        "X::Package::UseLib",
        false,
        "Cannot 'use lib' inside a {what}",
    ),
    (
        "X::Pairup::OddNumber",
        false,
        "Odd number of elements found for .pairup()",
    ),
    (
        "X::Parameter::AfterDefault",
        true,
        "The {type} '{modifier}' came after the default value. Did you mean: ...{modifier} {default}?",
    ),
    (
        "X::Parameter::BadType",
        true,
        "Class '{type:type|Mu}' is insufficiently type-like to qualify a parameter. Did you mean 'class'?",
    ),
    (
        "X::Parameter::Default::TypeCheck",
        false,
        "Default value '{got:gist|Nil}' will never bind to a {what|parameter} of type {expected:type|Nil}",
    ),
    (
        "X::Parameter::InvalidType",
        true,
        "Invalid typename '{typename}' in parameter declaration.[[suggestions| Did you mean {suggestions:quoted}?]]",
    ),
    (
        "X::Parameter::RW",
        true,
        "Parameter '{symbol}' expects a writable container (variable) as an argument, but got '{got:gist}' ({got:type}) as a value without a container.",
    ),
    (
        "X::Parameter::Twigil",
        true,
        "Parameters with a '{twigil}' twigil, like '{parameter}', are not allowed in signatures.",
    ),
    (
        "X::Parameter::TypedSlurpy",
        false,
        "Slurpy {kind} parameters with type constraints are not supported",
    ),
    (
        "X::Parameter::WrongOrder",
        false,
        "Cannot put {misplaced} parameter {parameter} after {after} parameters",
    ),
    (
        "X::ParametricConstant",
        false,
        "Parameterization of constants is forbidden",
    ),
    (
        "X::Phaser::Multiple",
        false,
        "Only one {block} block is allowed",
    ),
    (
        "X::PhaserExceptions",
        false,
        "Multiple exceptions were thrown by LEAVE/POST phasers",
    ),
    (
        "X::Placeholder::Attribute",
        false,
        "Cannot use placeholder parameter {placeholder} in an attribute initializer",
    ),
    (
        "X::Placeholder::Block",
        true,
        "Placeholder variable '{placeholder}' may not be used here because the surrounding block does not take a signature.",
    ),
    (
        "X::Placeholder::Mainline",
        false,
        "Cannot use placeholder parameter {placeholder} outside of a sub or block",
    ),
    (
        "X::Placeholder::NonPlaceholder",
        true,
        "'{variable_name}' has already been used as a non-placeholder in the surrounding {decl|block}, so you will confuse the reader if you suddenly declare {placeholder} here.",
    ),
    (
        "X::PoisonedAlias",
        true,
        "Cannot directly use poisoned alias '{alias}' because it was declared by several {package-type}s.[[package-name| Please access it via explicit package name like: '{package-name}::{alias}']]",
    ),
    (
        "X::Pragma::CannotPrecomp",
        false,
        "{what|This compilation unit} cannot be precompiled and thus cannot be used in a module",
    ),
    (
        "X::Pragma::CannotWhat",
        false,
        "'{what} {name}' is not an option.",
    ),
    (
        "X::Pragma::MustOneOf",
        false,
        "'{name}' pragma expects one parameter out of {alternatives}.",
    ),
    (
        "X::Pragma::NoArgs",
        false,
        "The '{name}' pragma does not take any arguments.",
    ),
    (
        "X::Pragma::OnlyOne",
        false,
        "The '{name}' pragma only takes one argument.",
    ),
    (
        "X::Pragma::Unknown",
        false,
        "The '{name}' pragma is unknown.",
    ),
    (
        "X::Pragma::UnknownArg",
        false,
        "Unknown argument '{arg:raku}' specified with the '{name}' pragma.",
    ),
    (
        "X::Promise::Combinator",
        false,
        "Can only use {combinator} to combine defined Promise objects",
    ),
    (
        "X::PseudoPackage::InDeclaration",
        false,
        "Cannot use pseudo package {pseudo-package} in {action}",
    ),
    (
        "X::QuoteWords::Missing::Closer",
        true,
        "Unable to parse quote-words subscript; couldn't find '{closer}' (corresponding '{opener}' was at line {line})",
    ),
    (
        "X::REPL::InvalidEnvironment",
        false,
        "Invalid REPL environment: {reason}",
    ),
    (
        "X::Range::CannotIterate",
        true,
        "Range cannot be iterated over because its starting point '{min:raku}' does not have a '.succ' method",
    ),
    (
        "X::Range::Incomparable",
        false,
        "Value of type '{topic:type}' cannot be compared with range {what-endpoint} of type '{endpoint:type}'",
    ),
    (
        "X::Range::InvalidArg",
        false,
        "{got:type} objects are not valid endpoints for Ranges",
    ),
    (
        "X::Redeclaration::Outer",
        true,
        "Lexical symbol '{symbol}' is already bound to an outer symbol. The implicit outer binding must be rewritten as 'OUTER::<{symbol}>' before you can unambiguously declare a new '{symbol}' in this scope.",
    ),
    (
        "X::Role::Attribute::Conflicts",
        false,
        "Attribute '{attribute}' conflicts in role '{target:type}' composition: declared in both '{from1:type}' and '{from2:type}'",
    ),
    (
        "X::Role::Attribute::Exists",
        false,
        "Attribute '{attribute}' already exists in the class '{target:type}', but a role also wishes to compose it",
    ),
    (
        "X::Role::BodyReturn",
        false,
        "Bad return value of role '{role:type}' body block; expected {expected} but got {got}",
    ),
    (
        "X::Role::Group::Documenting",
        false,
        "Parametric role group cannot be documented, use one of the candidates instead for '{role-name}'",
    ),
    (
        "X::Role::Initialization",
        false,
        "Can only supply an initialization value for a role if it has a single public attribute, but this is not the case for '{role:type}'",
    ),
    (
        "X::Role::Parametric::NoSuchCandidate",
        false,
        "No appropriate parametric role variant available for '{role:type|Mu}'[[hint|:\n    {hint:indented}]]",
    ),
    (
        "X::Routine::Unwrap",
        false,
        "Cannot unwrap routine: invalid wrap handle",
    ),
    (
        "X::Scheduler::CueInNaNSeconds",
        false,
        "Cannot pass NaN as a number of seconds to Scheduler.cue",
    ),
    (
        "X::Seq::Consumed",
        true,
        "The iterator of this {kind:type|Seq} is already in use/consumed by another {kind:type|Seq} (you might solve this by adding .cache on usages of the {kind:type|Seq}, or by assigning the {kind:type|Seq} into an array)",
    ),
    (
        "X::Seq::NotIndexable",
        false,
        "Cannot index a Seq; coerce it to a list or assign it to an array first",
    ),
    (
        "X::Sequence::Endpoint",
        false,
        "Incompatible endpoint for sequence: {from:raku} ... {endpoint:raku}",
    ),
    (
        "X::Set::Coerce",
        false,
        "Cannot coerce object of type {thing:type} to Set. To create a one-element set, pass it to the 'set' function",
    ),
    (
        "X::Signature::NameClash",
        false,
        "Name {name} used for more than one named parameter",
    ),
    (
        "X::Str::Match::x",
        false,
        "in Str.match, got invalid value of type {got:type} for :x, must be Int or Range",
    ),
    (
        "X::Str::Sprintf::Directives::Unsupported",
        false,
        "Directive {directive} is not valid in sprintf format '{sequence}'",
    ),
    (
        "X::Str::Subst::Adverb",
        false,
        "Cannot use :{name} adverb in Str.subst, got {got}",
    ),
    (
        "X::Str::Trans::IllegalKey",
        false,
        "in Str.trans, got illegal substitution key of type {key:type} (should be a Regex or Str)",
    ),
    (
        "X::Str::Trans::InvalidArg",
        false,
        "Only Pair objects are allowed as arguments to Str.trans, got {got:type}",
    ),
    (
        "X::Subscript::Negative",
        false,
        "Calculated index ({index}) is negative, but {type:type} allows only 0-based indexing",
    ),
    (
        "X::Supply::Combinator",
        false,
        "Can only use {combinator} to combine defined Supply objects",
    ),
    (
        "X::Supply::Migrate::Needs",
        false,
        ".migrate needs Supplies to be emitted",
    ),
    (
        "X::Supply::New",
        false,
        "Cannot directly create a Supply. You might want:\n - To use a Supplier in order to get a live supply\n - To use Supply.on-demand to create an on-demand supply\n - To create a Supply using a supply block",
    ),
    (
        "X::Symbol::Kind",
        false,
        "Cannot access '{symbol}' through {package}, because it is not declared as {kind}",
    ),
    (
        "X::Symbol::NotDynamic",
        false,
        "Cannot access '{symbol}' through {package}, because it is not declared as dynamic",
    ),
    (
        "X::Symbol::NotLexical",
        false,
        "Cannot access '{symbol}' through {package}, because it is not declared as lexical",
    ),
    (
        "X::Temporal::InvalidFormat",
        false,
        "Invalid {target|Date} string '{invalid-str}'; use {format} instead",
    ),
    (
        "X::Temporal::OutOfRange",
        false,
        "{what|Argument} out of range. Is: {got:gist|<unknown>}, should be in {range:gist|<unknown>}[[comment|; {comment}]]",
    ),
    (
        "X::TooLateForREPR",
        false,
        "Cannot change REPR of {type:type} now (must be set at initial declaration)",
    ),
    (
        "X::TooManyDimensions",
        false,
        "Cannot {operation} a {needed-dimensions} dimension {aggregate|array} with {got-dimensions} dimensions",
    ),
    (
        "X::Trait::NotOnNative",
        false,
        "Can't use trait '{type} {subtype}' on a native[[native| {native}]].",
    ),
    (
        "X::Trait::Unknown",
        false,
        "Can't use unknown trait '{type|unknown type}' -> '{subtype|unknown subtype}' in {declaring} declaration.",
    ),
    (
        "X::UnitScope::Invalid",
        false,
        "A unit-scoped {what} definition is not allowed {where};\n{suggestion|Please use the block form.}",
    ),
    (
        "X::UnitScope::MustHaveUnit",
        false,
        "Semicolon form of '{what}' without 'unit' is illegal. You probably want to use 'unit {what}'",
    ),
    (
        "X::UnitScope::TooLate",
        false,
        "Too late for unit-scoped {what} definition;\nPlease use the block form.",
    ),
    (
        "X::Useless::Declaration",
        true,
        "Useless declaration of a has-scoped method in {where}. Did you mean 'my method {name}'?",
    ),
    (
        "X::Value::Dynamic",
        false,
        "{what} value must be known at compile time",
    ),
    (
        "X::WheneverOutOfScope",
        false,
        "Cannot have a 'whenever' block outside the scope of a 'supply' or 'react' block",
    ),
    (
        "X::Worry::P5::BackReference",
        false,
        "To refer to a positional match capture, just use $0 (numbering starts at 0).\nParenthesize as \\(...) if you intended a capture of a single numeric value.",
    ),
    (
        "X::Worry::P5::LeadingZero",
        true,
        "Leading 0 has no meaning. If you meant to create an octal number, use '0o' prefix; like, '0o{value}'. If you meant to create a string, please add quotation marks.",
    ),
    (
        "X::Worry::P5::Reference",
        false,
        "To pass an array, hash or sub to a function in Raku, just pass it as is.\nFor other uses of Perl's ref operator consider binding with ::= instead.\nParenthesize as \\(...) if you intended a capture of a single variable.",
    ),
    (
        "X::Worry::Precedence::Range",
        false,
        "To {action} a range, parenthesize the whole range.\n(Or parenthesize the whole endpoint expression, if you meant that.)",
    ),
];

/// Fill `template` in from `attrs`: `{name}` is the attribute `name` (empty
/// when undefined), `{name|text}` the same with a default, `{name:how}` renders
/// it as [`render`] says, `[[name|text]]` is `text` when the attribute is
/// defined and true, and `{{` is a brace.
// Cost: O(n), n = length of the result.
pub(super) fn fill(template: &str, attrs: &AttrMap) -> String {
    let mut out = String::with_capacity(template.len());
    let mut rest = template;
    while let Some(at) = rest.find(['{', '[']) {
        out.push_str(&rest[..at]);
        rest = &rest[at..];
        if let Some(after) = rest.strip_prefix("[[") {
            let (section, tail) = after.split_once("]]").unwrap_or((after, ""));
            let (name, text) = section.split_once('|').unwrap_or((section, ""));
            if defined_attr(attrs, name).is_some_and(Value::truthy) {
                out.push_str(&fill(text, attrs));
            }
            rest = tail;
        } else if let Some(after) = rest.strip_prefix("{{") {
            out.push('{');
            rest = after;
        } else if let Some(after) = rest.strip_prefix('{') {
            let (slot, tail) = after.split_once('}').unwrap_or((after, ""));
            let (slot, default) = slot.split_once('|').unwrap_or((slot, ""));
            match slot.split_once(':') {
                Some((name, how)) => out.push_str(&render(attrs.get(name), how, default)),
                None => out.push_str(&attr_str_or(attrs, slot, default)),
            }
            rest = tail;
        } else {
            out.push('[');
            rest = &rest[1..];
        }
    }
    out.push_str(rest);
    out
}

/// The attribute value `value` as the `how` of a template slot asks: `type`
/// its type's name, `gist` and `raku` those methods' text, `name` a type
/// object's name or a value's string, `quoted` a list's elements in quotes,
/// `lines` one element a line, `commas` them separated by commas and `indented` a text's further lines under its
/// first. An unset one is `default`, or `Any`.
// Cost: O(n), n = length of the result.
pub(super) fn render(value: Option<&Value>, how: &str, default: &str) -> String {
    let set = value.filter(|v| !v.is_nil() && !is_unset(v));
    let Some(value) = set else {
        return match (how, default) {
            ("quoted" | "lines" | "commas" | "indented", _) => String::new(),
            ("gist", "") => "(Any)".to_string(),
            (_, "") => "Any".to_string(),
            _ => default.to_string(),
        };
    };
    match how {
        "type" => type_name(value),
        "gist" => crate::value::gist::gist_value(value),
        "raku" => crate::value::raku_repr::raku_value(value),
        "name" => match value.view() {
            ValueView::Package(name) => name.resolve().to_string(),
            _ => value.to_string_value(),
        },
        "quoted" => quoted(&strings(value)),
        "lines" => strings(value).join("\n    "),
        "commas" => strings(value).join(", "),
        _ => value.to_string_value().replace('\n', "\n    "),
    }
}

/// The name of `value`'s type, a type object's own.
// Cost: O(n), n = length of the name.
pub(super) fn type_name(value: &Value) -> String {
    match value.view() {
        ValueView::Package(name) => name.resolve().to_string(),
        ValueView::Array(_, ArrayKind::List | ArrayKind::ItemList) => "List".to_string(),
        _ => what_type_name(value),
    }
}

/// Whether `value` is the type object an unset attribute is declared with.
// Cost: O(1).
fn is_unset(value: &Value) -> bool {
    matches!(value.view(), ValueView::Package(name)
        if name == crate::symbol::wk::any() || name.resolve() == "Mu")
}

/// The elements of a list-valued attribute as strings; a lone value is one.
// Cost: O(n), n = total length of the strings.
fn strings(value: &Value) -> Vec<String> {
    items(value).iter().map(Value::to_string_value).collect()
}

// Cost: O(e), e = elements.
fn items(value: &Value) -> Vec<Value> {
    match value.view() {
        ValueView::Array(items, _) => items.iter().map(Value::descalarize).cloned().collect(),
        ValueView::Nil | ValueView::Package(_) => Vec::new(),
        _ => vec![value.clone()],
    }
}

// Cost: O(n), n = total length of the names.
fn quoted(names: &[String]) -> String {
    let quoted: Vec<String> = names.iter().map(|name| format!("'{name}'")).collect();
    quoted.join(", ")
}

/// `a`, `a or b`, `a, b or c`, with `word` for the `or`.
// Cost: O(n), n = total length of the names.
fn enumerated(names: &[String], word: &str) -> String {
    match names {
        [] => String::new(),
        [one] => one.clone(),
        [head @ .., last] => format!("{} {word} {last}", head.join(", ")),
    }
}

fn attr_items(attrs: &AttrMap, name: &str) -> Vec<Value> {
    attrs.get(name).map(items).unwrap_or_default()
}

pub(super) fn attr_strings(attrs: &AttrMap, name: &str) -> Vec<String> {
    attrs.get(name).map(strings).unwrap_or_default()
}

/// The keys of the hash attribute `name`, sorted.
// Cost: O(k log k), k = the keys.
fn attr_keys(attrs: &AttrMap, name: &str) -> Vec<String> {
    let mut keys: Vec<String> = match defined_attr(attrs, name).map(Value::view) {
        Some(ValueView::Hash(map)) => map.keys().cloned().collect(),
        _ => Vec::new(),
    };
    keys.sort();
    keys
}

/// `X::Undeclared::Symbols` built by a program from its hashes: one section
/// for each kind of name, a name per line with the lines it is used at. As in
/// rakudo, a single use at line 1 names no line.
// Cost: O(n log n), n = the names.
fn undeclared_symbols(attrs: &AttrMap) -> String {
    let mut out = String::new();
    for (table, suggestions, heading) in [
        ("post_types", "", "Illegally post-declared type"),
        ("unk_types", "type_suggestion", "Undeclared name"),
        ("unk_routines", "routine_suggestion", "Undeclared routine"),
    ] {
        let names = attr_keys(attrs, table);
        if names.is_empty() {
            continue;
        }
        out.push_str(heading);
        out.push_str(if names.len() == 1 { ":\n" } else { "s:\n" });
        for name in names {
            let entry = |hash: &str| match defined_attr(attrs, hash).map(Value::view) {
                Some(ValueView::Hash(map)) => map.get(&name).map(strings).unwrap_or_default(),
                _ => Vec::new(),
            };
            let lines = entry(table);
            let used = match lines.as_slice() {
                [] => String::new(),
                [line] if line == "1" => String::new(),
                [line] => format!("at line {line}"),
                lines => format!("at lines {}", lines.join(", ")),
            };
            out.push_str(&format!("    {name} used {used}"));
            let suggested = entry(suggestions);
            if !suggested.is_empty() {
                out.push_str(&format!(". Did you mean {}?", quoted(&suggested)));
            }
            out.push('\n');
        }
    }
    out
}

/// The message of the exception an attribute holds.
// Cost: O(m), m = length of the message.
fn nested_message(exception: &Value) -> String {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = exception.view()
    else {
        return exception.to_string_value();
    };
    let attrs = attributes.as_map();
    ["message", "payload"]
        .iter()
        .find_map(|name| defined_attr(&attrs, name).map(Value::to_string_value))
        .or_else(|| format_exception_message(&class_name.resolve(), &attrs))
        .unwrap_or_default()
}

/// `text` with every line indented by four columns.
// Cost: O(n), n = length of `text`.
fn indented(text: &str) -> String {
    let lines: Vec<String> = text.lines().map(|line| format!("    {line}")).collect();
    lines.join("\n")
}

/// Whether `template` names no attribute.
// Cost: O(n), n = length of `template`.
pub(super) fn has_no_slot(template: &str) -> bool {
    !template.contains('{') && !template.contains("[[")
}

/// Whether [`TEMPLATES`] holds a text for `class_name` that names no attribute.
// Cost: O(log t + n), t = the templates, n = length of the text.
pub(super) fn is_fixed_text(class_name: &str) -> bool {
    TEMPLATES
        .binary_search_by(|(name, ..)| (*name).cmp(class_name))
        .is_ok_and(|at| has_no_slot(TEMPLATES[at].2))
}

/// The message of a core exception class whose text no other table holds, or
/// `None` for a class with none here.
// Cost: O(log t + n), t = the templates, n = length of the message.
pub(super) fn core_message(class_name: &str, attrs: &AttrMap) -> Option<String> {
    if let Ok(at) = TEMPLATES.binary_search_by(|(name, ..)| (*name).cmp(class_name)) {
        let (_, wrap, template) = TEMPLATES[at];
        let text = fill(template, attrs);
        return Some(if wrap { wrapped(&text) } else { text });
    }
    Some(match class_name {
        "X::Adverb" => {
            let nogo = attr_strings(attrs, "nogo");
            let unexpected = attr_strings(attrs, "unexpected");
            let mut parts = Vec::new();
            if !unexpected.is_empty() {
                parts.push(match unexpected.as_slice() {
                    [one] => format!("unexpected adverb '{one}'"),
                    many => format!("{} unexpected adverbs ({})", many.len(), quoted(many)),
                });
            }
            if !nogo.is_empty() {
                parts.push(format!(
                    "unsupported combination of adverbs ({})",
                    quoted(&nogo)
                ));
            }
            let what = attr_str(attrs, "what");
            let mut words = vec![
                capitalized(&parts.join(" and ")),
                "passed to".to_string(),
                what,
            ];
            words.retain(|word| !word.is_empty());
            wrapped(&format!(
                "{} on '{}'.",
                words.join(" "),
                attr_str(attrs, "source")
            ))
        }
        "X::Attribute::Required" => {
            // A numeric `why` is the bare `is required`.
            let why = defined_attr(attrs, "why")
                .filter(|why| matches!(why.view(), ValueView::Str(_)))
                .map(|why| format!(" because {}", why.to_string_value()));
            let name = attr_str(attrs, "name");
            match why {
                Some(why) => format!(
                    "The attribute '{name}' is required{why},\nbut you did not provide a value for it."
                ),
                None => format!(
                    "The attribute '{name}' is required, but you did not provide a value for it."
                ),
            }
        }
        "X::Bind::Rebind" => {
            let target = attr_str(attrs, "target");
            if target.starts_with(|c: char| c.is_alphabetic()) {
                let kind = if defined_attr(attrs, "is-type").is_some_and(Value::truthy) {
                    "Types cannot be rebound"
                } else {
                    "it is a term and terms cannot be rebound"
                };
                format!("Cannot bind to '{target}' because {kind}")
            } else {
                wrapped(&format!(
                    "Cannot bind to '{target}' because it was bound in a signature and variables \
                     bound in signatures cannot be rebound unless they were declared with the 'is \
                     rw' or 'is copy' traits"
                ))
            }
        }
        "X::Coerce::Impossible" => fill(
            "Impossible coercion from '{from-type:type|Mu}' into '{target-type:type|Mu}': {hint}",
            attrs,
        ),
        "X::Coerce::Role" => {
            let exception = defined_attr(attrs, "exception")?;
            format!(
                "{} died with {} while trying to pun the target role; exception details:\n\n{}",
                fill(
                    "Coercion from '{from-type:type|Mu}' into '{target-type:type|Mu}'",
                    attrs
                ),
                type_name(exception),
                indented(&nested_message(exception))
            )
        }
        "X::Role::Instantiation" => {
            let exception = defined_attr(attrs, "exception")?;
            format!(
                "{} because it died with {}; exception details:\n\n{}",
                fill("Could not instantiate role '{role:type}'", attrs),
                type_name(exception),
                indented(&nested_message(exception))
            )
        }
        "X::Comp::BeginTime" => {
            let exception = defined_attr(attrs, "exception")?;
            format!(
                "An exception {} occurred while {}:\n{}",
                type_name(exception),
                attr_str(attrs, "use-case"),
                nested_message(exception)
            )
        }
        "X::Comp::Group" => {
            let mut parts = attr_items(attrs, "sorrows");
            parts.extend(defined_attr(attrs, "panic").cloned());
            parts.extend(attr_items(attrs, "worries"));
            let texts: Vec<String> = parts.iter().map(nested_message).collect();
            texts.join("\n")
        }
        "X::Comp::FailGoal" => {
            let place = match attr_str(attrs, "filename-real").as_str() {
                "" => "line ".to_string(),
                file => format!("{file}:"),
            };
            format!(
                "{} (corresponding starter was at {place}{})",
                fill(
                    "Unable to parse expression in {dba}; couldn't find final {goal}",
                    attrs
                ),
                attr_str(attrs, "line-real")
            )
        }
        "X::Comp::NYI" => {
            let head = match attr_str(attrs, "feature").as_str() {
                "" => "Not".to_string(),
                feature => format!("{feature} not"),
            };
            format!(
                "{head} yet implemented. Sorry.{}",
                fill(
                    "[[did-you-mean|\nDid you mean: {did-you-mean:gist}?]][[workaround|\nWorkaround: {workaround}]]",
                    attrs
                )
            )
        }
        "X::NYI::Available" => {
            let available = attr_strings(attrs, "available");
            if available.is_empty() {
                return None;
            }
            format!(
                "Please install {} for {} support. ",
                enumerated(&available, "or"),
                attr_str(attrs, "feature")
            )
        }
        "X::Comp::Trait::Invalid" | "X::Trait::Invalid" => {
            let head = fill(
                "Cannot use '{type} {subtype}' on {declaring}[[name| '{name}']]",
                attrs,
            );
            match attr_str(attrs, "reason").as_str() {
                "" => format!("{head}."),
                reason => format!("{head} because:\n{}", indented(reason)),
            }
        }
        "X::Comp::Trait::Scope" | "X::Trait::Scope" => {
            let declaring = attr_str(attrs, "declaring");
            let mut text = fill(
                "Can't apply trait '{type} {subtype}' on a {scope} scoped {declaring}.",
                attrs,
            );
            let supported = attr_strings(attrs, "supported");
            if !supported.is_empty() {
                text.push_str(&format!(
                    " Only {} scoped {declaring}s are supported.",
                    enumerated(&supported, "and")
                ));
            }
            text
        }
        "X::Comp::TypeCheck" => format!(
            "Type check failed in {}; {}",
            attr_str(attrs, "operation"),
            type_check_detail(attrs)
        ),
        "X::TypeCheck::Splice" => format!(
            "Type check failed in {}; {}",
            attr_str(attrs, "action"),
            type_check_detail(attrs)
        ),
        "X::TypeCheck::Attribute::Default" => {
            let (expected, got) = type_check_sides(attrs);
            format!(
                "{} default value {got} to attribute '{}', it expects: {expected}",
                fill("Can never {operation}", attrs),
                attr_str(attrs, "name"),
            )
        }
        // Rakudo's `message` names `$!symbol`; with none it dies, so there is
        // no text to build.
        "X::TypeCheck::Assignment" => {
            let symbol = defined_attr(attrs, "symbol")?.to_string_value();
            let to = match symbol.as_str() {
                "" => String::new(),
                symbol => format!(" to {symbol}"),
            };
            let hint = " (perhaps Nil was assigned to a :D which had no default?)";
            format!(
                "Type check failed in assignment{to}; {}",
                type_check_detail_or_itself(attrs, "type", hint)
            )
        }
        "X::TypeCheck::Argument" => {
            let proto = defined_attr(attrs, "protoguilt").is_some_and(Value::truthy);
            format!(
                "Calling {}({}) will never work with {} {}",
                attr_str(attrs, "objname"),
                attr_strings(attrs, "arguments").join(", "),
                if proto {
                    "signature of the proto"
                } else {
                    "declared signature"
                },
                attr_strings(attrs, "signature").concat()
            )
        }
        "X::TypeCheck::Binding::Parameter" => {
            let truthy = |name| defined_attr(attrs, name).is_some_and(Value::truthy);
            let what = attr_str_or(
                attrs,
                "what",
                if truthy("constraint") {
                    "Constraint type"
                } else {
                    "Type"
                },
            );
            let to = match attr_str(attrs, "symbol").as_str() {
                "" => "anonymous parameter".to_string(),
                symbol => format!("parameter '{symbol}'"),
            };
            let detail = type_check_detail_or_itself(attrs, "type", "");
            let note = if truthy("omitted") {
                format!("\n{OMITTED_OPTIONAL_NOTE}")
            } else {
                String::new()
            };
            format!("{what} check failed in binding to {to}; {detail}{note}")
        }
        "X::Parameter::InvalidConcreteness" => {
            let truthy = |name| defined_attr(attrs, name).is_some_and(Value::truthy);
            let named = |name: &str| match attr_str(attrs, name) {
                text if text.is_empty() => "<anon>".to_string(),
                text => text,
            };
            invalid_concreteness_message(
                &attr_str(attrs, "expected"),
                &attr_str(attrs, "got"),
                &named("routine"),
                &named("param"),
                truthy("should-be-concrete"),
                truthy("param-is-invocant"),
            )
        }
        "X::Str::Sprintf::Directives::BadType" => {
            let head = match attr_str(attrs, "expected").as_str() {
                "" => "Directive %{directive} not applicable for value of type {type}",
                _ => "Directive %{directive} expected a {expected} value, not a {type}",
            };
            fill(
                &format!("{head}[[value| ({{value}})]] in format '{{format}}'"),
                attrs,
            )
        }
        "X::Hash::Store::OddNumber" => {
            let found = attr_str(attrs, "found");
            let last = attrs
                .get("last")
                .filter(|last| {
                    // An unset one is `Mu`; `Any` was given.
                    !last.is_nil()
                        && !matches!(last.view(), ValueView::Package(name) if name.resolve() == "Mu")
                })
                .map(|last| match last.view() {
                    ValueView::Package(name) => format!("type object '{}'", name.resolve()),
                    _ => crate::value::raku_repr::raku_value(last),
                });
            let detail = match last {
                Some(last) if found == "1" => format!("Only saw: {last}"),
                Some(last) => {
                    format!("Found {found} (implicit) elements:\nLast element seen: {last}")
                }
                None => format!("Found {found} (implicit) elements"),
            };
            format!("Odd number of elements found where hash initializer expected:\n{detail}")
        }
        "X::HyperOp::Infinite" => {
            let operator = attr_str(attrs, "operator");
            match attr_str(attrs, "side").as_str() {
                "both" => {
                    format!("Lists on both sides of hyperop of {operator} are known to be infinite")
                }
                side => {
                    format!("List on {side} side of hyperop of {operator} is known to be infinite")
                }
            }
        }
        "X::IO::Chmod" | "X::IO::Mkdir" => {
            let mode = match defined_attr(attrs, "mode")?.view() {
                ValueView::Int(mode) => mode,
                ValueView::Str(text) => text.trim().parse().ok()?,
                _ => defined_attr(attrs, "mode")?.to_f64() as i64,
            };
            let path = attr_str(attrs, "path");
            let error = attr_str(attrs, "os-error");
            if class_name == "X::IO::Chmod" {
                format!("Failed to set the mode of '{path}' to '0o{mode:03o}': {error}")
            } else {
                format!("Failed to create directory '{path}' with mode '0o{mode:03o}': {error}")
            }
        }
        "X::Import::OnlystarProto" | "X::Import::Redeclaration" => {
            let symbols = attr_strings(attrs, "symbols");
            let package = attr_str(attrs, "source-package-name");
            let onlystar = class_name == "X::Import::OnlystarProto";
            wrapped(&match (symbols.as_slice(), onlystar) {
                ([one], true) => format!(
                    "Cannot import symbol '{one}' from '{package}', because only onlystar-protos \
                     ('proto foo(|) *') can be merged."
                ),
                ([one], false) => format!(
                    "Cannot import symbol '{one}' from '{package}', because it already exists in \
                     this lexical scope."
                ),
                (many, true) => format!(
                    "Cannot import the following symbols from '{package}', only onlystar-protos \
                     ('proto foo(|) *') can be merged: {}.",
                    quoted(many)
                ),
                (many, false) => format!(
                    "Cannot import the following symbols from '{package}', because they already \
                     exist in this lexical scope: {}.",
                    quoted(many)
                ),
            })
        }
        "X::Inheritance::UnknownParent" => {
            let head = fill(
                "'{child}' cannot inherit from '{parent}' because it is unknown.",
                attrs,
            );
            match attr_strings(attrs, "suggestions").as_slice() {
                [] => head,
                [one] => format!("{head}\nDid you mean '{one}'?\n"),
                many => {
                    let lines: Vec<String> =
                        many.iter().map(|name| format!("    '{name}'\n")).collect();
                    format!("{head}\nDid you mean one of these?\n{}", lines.concat())
                }
            }
        }
        "X::InvalidCodepoint" => {
            let code = attr_str(attrs, "code");
            if code.parse::<i64>().is_ok_and(|code| code > 0x10_FFFF) {
                format!("Invalid codepoint {code}; must not exceed 0x10ffff (1114111)")
            } else {
                format!("Invalid surrogate codepoint {code}")
            }
        }
        "X::Numeric::Confused" => {
            let base = attr_str(attrs, "base");
            let num = render(attrs.get("num"), "raku", "");
            let mut text = format!(
                "This call only converts base-{base} strings to numbers; value {num} is of type \
                 {}, so cannot be converted!",
                render(attrs.get("num"), "type", "")
            );
            if attrs
                .get("num")
                .is_some_and(|n| matches!(n.view(), ValueView::Int(_)))
            {
                text.push_str(&format!(
                    "\n(If you really wanted to convert {num} to a base-{base} string, use \
                     {num}.base({base}) instead.)"
                ));
            }
            text
        }
        "X::Obsolete" => format!(
            "Unsupported use of {}. {} please use: {}.",
            attr_str(attrs, "old"),
            capitalized(&attr_str_or(attrs, "when", "in Raku")),
            attr_str(attrs, "replacement")
        ),
        "X::Parameter::Default" => fill(
            if defined_attr(attrs, "parameter").is_some() {
                "Cannot put default on {how} parameter {parameter}"
            } else {
                "Cannot put default on anonymous {how} parameter"
            },
            attrs,
        ),
        "X::Parameter::MultipleTypeConstraints" => {
            let who = match attr_str(attrs, "parameter").as_str() {
                "" => "A parameter".to_string(),
                name => format!("Parameter {name}"),
            };
            format!("{who} may only have one prefix type constraint")
        }
        "X::Parameter::Placeholder" => {
            let kind = capitalized(&defined_attr(attrs, "type")?.to_string_value());
            wrapped(&fill(
                &format!(
                    "{kind} placeholder variables like '{{parameter}}' are not allowed in \
                     signatures. Did you mean: '{{right}}' ?"
                ),
                attrs,
            ))
        }
        "X::Phaser::PrePost" => {
            let what = if attr_str_or(attrs, "phaser", "PRE") == "PRE" {
                "Precondition"
            } else {
                "Postcondition"
            };
            match attr_str(attrs, "condition").trim() {
                "" => format!("{what} failed"),
                condition => format!("{what} '{condition}' failed"),
            }
        }
        "X::Proc::Unsuccessful" => {
            let ValueView::Instance { attributes, .. } = defined_attr(attrs, "proc")?.view() else {
                return None;
            };
            let proc = attributes.as_map();
            format!(
                "The spawned command '{}' exited unsuccessfully (exit code: {}, signal: {})",
                attr_strings(&proc, "command")
                    .first()
                    .cloned()
                    .unwrap_or_default(),
                attr_str(&proc, "exitcode"),
                attr_str(&proc, "signal")
            )
        }
        "X::Range::Rand::InvalidEndpoints" => {
            let bound = |name| defined_attr(attrs, name).map_or(0.0, Value::to_f64);
            let (min, max) = (bound("min"), bound("max"));
            if min.is_nan() || max.is_nan() {
                "Impossible to get a random from a range with a NaN endpoint".to_string()
            } else if min == max {
                "Impossible to generate random numbers for a range where endpoints are equal"
                    .to_string()
            } else if min > max && min.is_finite() && max.is_finite() {
                fill(
                    "Impossible to get a random number from range containing no values.\nThe \
                     sequence (...) operator supports descension between {min} and {max},\nbut for \
                     a random number between {min} and {max}, ({max}..{min}).rand is\nlikely to be \
                     functionally equivalent to what was meant by ({min}..{max}).rand",
                    attrs,
                )
            } else {
                "Impossible to get a random number from an infinite range".to_string()
            }
        }
        "X::Redeclaration::Multi" => {
            let ambiguous: Vec<String> = attr_items(attrs, "ambiguous")
                .iter()
                .map(
                    |signature| match crate::value::signature::extract_sig_info(signature) {
                        Some(info) => crate::value::signature::signature_raku(&info, None),
                        None => crate::value::raku_repr::raku_value(signature),
                    },
                )
                .collect();
            format!(
                "{}\n\t{}",
                wrapped(&fill(
                    "Redeclaration of multi sub '{symbol}' with equivalent signatures would lead \
                     to ambiguous dispatch:",
                    attrs
                )),
                ambiguous.join("\n\t")
            )
        }
        "X::Nominalizable::NoWrappee" => {
            format!(
                "Can't find requested wrappee of {} on {}",
                attr_keys(attrs, "kinds").join(", or "),
                fill("{nominalizable:type|Mu}", attrs)
            )
        }
        "X::NotSingleGrapheme" => {
            let names: Vec<String> = attr_str(attrs, "characters")
                .chars()
                .map(|c| {
                    mutsu_syntax::ucd::unicode_name::char_name(c)
                        .unwrap_or_else(|| format!("<unassigned-{:04X}>", c as u32))
                })
                .collect();
            wrapped(&format!(
                "\"\\c[{}]\" did not resolve to a single grapheme",
                names.join(", ")
            ))
        }
        "X::Undeclared::Symbols" => undeclared_symbols(attrs),
        "X::Sequence::Deduction" => match defined_attr(attrs, "from") {
            Some(from) => format!(
                "Unable to deduce arithmetic or geometric sequence from: {}\nDid you really mean \
                 '..'?",
                from.to_string_value()
            ),
            None => "Unable to deduce sequence for some unfathomable reason".to_string(),
        },
        "X::Str::InvalidCharName" => {
            match defined_attr(attrs, "name")?.to_string_value().as_str() {
                "" => "Cannot use empty name as character name".to_string(),
                name => format!("Unrecognized character name [{name}]"),
            }
        }
        "X::Str::Sprintf::Directives::Count" => {
            let count = |name| defined_attr(attrs, name).map_or(0.0, Value::to_f64) as i64;
            let (used, have) = (count("args-used"), count("args-have"));
            let used_text = match used {
                1 => "1 argument".to_string(),
                n => format!("{n} arguments"),
            };
            let have_text = match have {
                0 => "no argument was".to_string(),
                1 => "1 argument was".to_string(),
                n => format!("{n} arguments were"),
            };
            let hint = if used > have {
                " Are you using an interpolated '$'?"
            } else {
                ""
            };
            wrapped(&format!(
                "Your printf-style directives specify {used_text}, but {have_text} supplied to \
                 format '{}'.{hint}",
                attr_str(attrs, "format")
            ))
        }
        _ => return None,
    })
}

/// Rakudo's `.naive-word-wrapper`.
// Cost: O(n), n = length of `text`.
fn wrapped(text: &str) -> String {
    naive_word_wrap(text, 72)
}

/// Raku's `.tc`.
// Cost: O(n), n = length of `text`.
pub(super) fn capitalized(text: &str) -> String {
    let mut chars = text.chars();
    match chars.next() {
        Some(first) => first.to_uppercase().chain(chars).collect(),
        None => String::new(),
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn templates_are_sorted_by_class() {
        assert!(super::TEMPLATES.is_sorted_by_key(|(class, ..)| *class));
    }
}
