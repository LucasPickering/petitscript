use crate::{
    World,
    asm::FunctionId,
    ast::{FunctionDefinition, Identifier},
    error::RuntimeErrorKind,
    value::{FromPetit, IntoPetit, Value},
};
use indexmap::IndexMap;
use std::{
    fmt::{self, Debug, Display},
    mem,
    sync::Arc,
};

/// A callable function
#[derive(Clone, Debug, PartialEq)]
pub struct Function(
    /// Boxed to reduce the size of `Value`
    Box<FunctionInner>,
);

impl Function {
    /// Placeholder name for anonymous functions
    ///
    /// TODO make this private once old executor is deleted (or inline it)
    pub(crate) const ANONYMOUS: &str = "<anonymous>";

    /// Create a new function
    ///
    /// A "user" function is a function defined in PetitScript, as opposed to a
    /// "native" function that's defined in Rust. TODO rename to `new`?
    pub(crate) fn user(
        definition: Arc<FunctionDefinition>,
        captures: Captures,
    ) -> Self {
        Self(Box::new(FunctionInner::User {
            definition,
            captures,
        }))
    }

    /// Create a new function
    ///
    /// A "user" function is a function defined in PetitScript, as opposed to a
    /// "native" function that's defined in Rust.
    ///
    /// TODO rename to `user`
    pub(crate) fn user_vm(
        id: FunctionId,
        name: Option<Arc<str>>,
        captures: Captures2,
    ) -> Self {
        Self(Box::new(FunctionInner::UserVm { id, name, captures }))
    }

    /// Create a new native function
    ///
    /// Generally it's more convenient to call
    /// [`Object::insert_fn`](crate::value::Object::insert_fn)
    /// or [`Exports::export_fn`](crate::Exports::export_fn).
    pub fn native<F, Args, Out>(name: impl Into<Arc<str>>, function: F) -> Self
    where
        F: 'static + Fn(&World, Args) -> Out + Send + Sync,
        Args: FromPetitArgs,
        Out: IntoPetitResult,
    {
        Self(Box::new(FunctionInner::Native {
            name: name.into(),
            function: NativeFunction::new(function),
        }))
    }

    /// Create a bound function
    ///
    /// This will bind the function definition to the given receiver. The name
    /// will always be present for bound functions because they're only
    /// accessible through the prototype, which can only be accessed via
    /// string keys.
    pub(crate) fn bound(
        name: impl Into<Arc<str>>,
        function: BoundFunction,
        receiver: Value,
    ) -> Self {
        Self(Box::new(FunctionInner::Bound {
            name: name.into(),
            function,
            receiver: Box::new(receiver),
        }))
    }

    /// Get the display name for this function
    ///
    /// A function's name is inferred from its declaration. Anonymous functions
    /// (those that aren't bound to an identifier at definition time) have no
    /// name.
    pub fn name(&self) -> Option<&str> {
        match self.inner() {
            FunctionInner::User { definition, .. } => {
                definition.name.as_ref().map(Identifier::as_str)
            }
            FunctionInner::UserVm { name, .. } => name.as_deref(),
            FunctionInner::Native { name, .. }
            | FunctionInner::Bound { name, .. } => Some(name),
        }
    }

    pub(crate) fn inner(&self) -> &FunctionInner {
        &self.0
    }
}

impl Display for Function {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let kind = match self.inner() {
            FunctionInner::User { .. } | FunctionInner::UserVm { .. } => "user",
            FunctionInner::Native { .. } | FunctionInner::Bound { .. } => {
                "native"
            }
        };
        write!(
            f,
            "[Function `{}` ({kind})]",
            self.name().unwrap_or(Self::ANONYMOUS)
        )
    }
}

/// Inner implementation of [`Function`]
///
/// This is a separate type to prevent exposing the innards of this type to
/// consumers. It adds some extra ugliness, but keeps the external API much
/// simpler.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum FunctionInner {
    /// A function defined in PetitScript code
    ///
    /// All user functions are closures, meaning they capture their environment
    /// when created. References to outside variables can be used within the
    /// function body.
    User {
        /// A pointer to the function's definition.
        ///
        /// This is reference-counted so the function can be cheaply clonable.
        /// We expect to clone definitions once from the AST during
        /// value creation, but after that the value can be cloned
        /// cheaply.
        definition: Arc<FunctionDefinition>,
        /// All external bound values captured by this function
        ///
        /// It would be much easier to just store a pointer to the parent's
        /// scope, but we need functions to be serializable so we have to store
        /// the raw values instead. This must contain a reference to every
        /// captured identifier in the function definition; if an identifier is
        /// referenced in the function but not available in the parent scope,
        /// it won't be captured in either the definition or here. In that
        /// case, it must either be provided by the global scope or we'll
        /// hit a reference error.
        captures: Captures,
    },

    /// TODO
    UserVm {
        /// TODO
        id: FunctionId,
        /// Display name for this function
        ///
        /// `None` for anonymous functions.
        name: Option<Arc<str>>,
        /// Values closed over by this function
        ///
        /// This captures every value referenced by the function body but
        /// defined outside it (except globals). The order matches the lexical
        /// ordering of each value usage. Values referenced multiple times will
        /// only be captured once each.
        ///
        /// In this example, `captures` will be `[1, 2]`. When this function is
        /// called, the runtime will unpack the captures onto the stack
        /// *before* the function parameters, allowing them to be referenced
        /// within parameter's init expressions.
        ///
        /// ```notrust
        /// const a = 1;
        /// const b = 2;
        /// const f = () => {
        ///   return a + b + a;
        /// };
        /// ```
        captures: Captures2,
    },

    /// A function defined in Rust
    Native {
        /// Display name for this function
        ///
        /// Native functions should always be created via [`Function::native`],
        /// which requires a name to be given. There's no such thing as an
        /// anonymous native function. This is for labelling purposes only; it
        /// does not affect program behavior beyond its `toString()` output.
        name: Arc<str>,
        /// Pointer to this function's definition in the native function
        /// table
        function: NativeFunction,
    },

    /// A special case of a native function that is bound to a particular
    /// method receiver
    ///
    /// This is used to implement prototype functions. In the example
    /// `array.includes(3)`, `array.includes` represents a bound
    /// function value.
    ///
    /// Prototypes cannot be modified externally. Therefore, there is no way to
    /// create a bound function in external consumers.
    Bound {
        /// Display name for this function
        ///
        /// Native functions should always be created via
        /// [`Exports::export_fn`](crate::Exports::export_fn),
        /// which requires a name to be given. There's no such thing as an
        /// anonymous native function. This is for labelling purposes only;
        /// it does not affect program behavior beyond its `toString()` output.
        name: Arc<str>,
        /// Pointer to this function's definition in the native function table
        function: BoundFunction,
        /// The value bound to this method
        ///
        /// This is akin to the `self` value in Rust or Python methods. Unlike
        /// JS, PS doesn't support accessing the receiver via the `this`
        /// keyword, because bound functions can only be defined natively and
        /// not in PS code.
        receiver: Box<Value>,
    },
}

/// List of values captured in a closure
///
/// Like all values, this is list is immutable. The `Arc<[Value]>` makes it
/// smaller and cheaper to clone than a `Vec`.
///
/// TODO rename
pub type Captures2 = Arc<[Value]>;

/// A set of captured values for a closure
#[derive(Clone, Debug, Default, PartialEq)]
pub(crate) struct Captures(
    /// This is boxed to limit this enum's size. This cuts down on the
    /// size of the top-level `Value` enum dramatically.
    Box<IndexMap<String, Value>>,
);

/// Useful for building test data
impl<I: IntoIterator<Item = (&'static str, Value)>> From<I> for Captures {
    fn from(value: I) -> Self {
        value.into_iter().map(|(k, v)| (k.to_owned(), v)).collect()
    }
}

impl<'a> IntoIterator for &'a Captures {
    type Item = (&'a String, &'a Value);
    type IntoIter = <&'a IndexMap<String, Value> as IntoIterator>::IntoIter;

    fn into_iter(self) -> Self::IntoIter {
        self.0.iter()
    }
}

impl FromIterator<(String, Value)> for Captures {
    fn from_iter<T: IntoIterator<Item = (String, Value)>>(iter: T) -> Self {
        Self(Box::new(iter.into_iter().collect()))
    }
}

/// Function defined in Rust to be called from PetitScript
#[derive(Clone)]
pub(crate) struct NativeFunction(
    #[expect(
        clippy::type_complexity,
        reason = "Cannot use typedef with dyn type"
    )]
    Arc<
        dyn Fn(&World, Vec<Value>) -> Result<Value, RuntimeErrorKind>
            + Send
            + Sync,
    >,
);

impl NativeFunction {
    /// Wrap a Rust function to make it callable from PetitScript
    fn new<F, Args, Out>(f: F) -> Self
    where
        F: 'static + Fn(&World, Args) -> Out + Send + Sync,
        Args: FromPetitArgs,
        Out: IntoPetitResult,
    {
        // Wrap the lambda with logic to convert input/output/error, and box it
        let function = move |world: &World, args: Vec<Value>| {
            // TODO add error context
            let args = Args::from_petit_args(args)?;
            let output = f(world, args).into_petit_result()?;
            output.into_petit().map_err(RuntimeErrorKind::Value)
        };
        Self(Arc::new(function))
    }

    /// Invoke this function
    pub(crate) fn call(
        &self,
        world: &World,
        arguments: Vec<Value>,
    ) -> Result<Value, RuntimeErrorKind> {
        (self.0)(world, arguments)
    }
}

impl Debug for NativeFunction {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "NativeFunction(0x{:x})",
            // Print the pointer to the function as something identifying
            Arc::as_ptr(&self.0).cast::<()>() as usize
        )
    }
}

impl PartialEq for NativeFunction {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

/// Function defined in Rust to be called from PetitScript, bound to a value
///
/// Bound functions are accessible via prototypes, such as `[].includes()`.
/// They differ from native functions in that they receiver their bound value
/// as an additional argument.
#[derive(Clone)]
pub(crate) struct BoundFunction(
    #[expect(
        clippy::type_complexity,
        reason = "Cannot use typedef with dyn type"
    )]
    Arc<
        dyn Fn(&World, Value, Vec<Value>) -> Result<Value, RuntimeErrorKind>
            + Send
            + Sync,
    >,
);

impl BoundFunction {
    /// Wrap a Rust function to make it callable from PetitScript
    pub(crate) fn new<F, This, Args, Out>(f: F) -> Self
    where
        F: 'static + Fn(&World, This, Args) -> Out + Send + Sync,
        This: FromPetit,
        Args: FromPetitArgs,
        Out: IntoPetitResult,
    {
        // Wrap the lambda with logic to convert input/output/error, and box it
        let function = move |world: &World, this: Value, args: Vec<Value>| {
            // TODO add error context
            let this = This::from_petit(this.clone())?;
            let args = Args::from_petit_args(args)?;
            let output = f(world, this, args).into_petit_result()?;
            output.into_petit().map_err(RuntimeErrorKind::Value)
        };
        Self(Arc::new(function))
    }

    /// Invoke this function
    pub(crate) fn call(
        &self,
        world: &World,
        receiver: Value,
        arguments: Vec<Value>,
    ) -> Result<Value, RuntimeErrorKind> {
        (self.0)(world, receiver, arguments)
    }
}

impl Debug for BoundFunction {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "BoundFunction(0x{:x})",
            // Print the pointer to the function as something identifying
            Arc::as_ptr(&self.0).cast::<()>() as usize
        )
    }
}

impl PartialEq for BoundFunction {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

/// Convert a value to native function arguments
pub trait FromPetitArgs: Sized {
    fn from_petit_args(args: Vec<Value>) -> Result<Self, RuntimeErrorKind>;
}

/// A recursive macro to pull a static number of arguments out of the arg array,
/// convert each one according to its FromPetit impl, then pass them all to a
/// function
macro_rules! call_fn {
    // Entrypoint - pass a function you want called, the array of arguments to
    // convert, and a list of the static types of each argument
    ($args:expr, ($($arg_types:ident,)*)) => {
        call_fn!(@step $args, 0usize, (), ($($arg_types,)*))
    };
    // Recursive step - Pop the next arg type off the front of a list, then
    // generate an expression to pull the corresponding arg out of the array
    // and convert it
    (@step
        $args:expr, // Untyped arg array
        $index:expr, // Index of the *next* arg to convert
        ($($acc:expr,)*), // Args that have been converted so far
        // Types of args that have yet to be converted
        ($first:ident, $($rest:ident,)*)
    ) => {
        call_fn!(@step
            $args,
            $index + 1,
            ($($acc,)* get_arg($args, $index)?,),
            ($($rest,)*)
        )
    };
    // Base case - all args have been converted. Call the function with all our
    // arg expressions
    (@step $args:expr, $_index:expr, ($($acc:expr,)*), ()) => {
        ($($acc,)*)
    };
}

/// Generate an implementation of FromPetitArgs for a fixed number of arguments
macro_rules! impl_from_petit_args {
    ($($arg_types:ident),*) => {
        impl<'a, $($arg_types,)*> FromPetitArgs for ($($arg_types,)*)
            where $($arg_types: FromPetit,)*
        {
            fn from_petit_args(mut args: Vec<Value>) ->
                Result<Self, RuntimeErrorKind>
            {
                Ok(call_fn!(&mut args, ($($arg_types,)*)))
            }
        }
    };
}

impl FromPetitArgs for () {
    fn from_petit_args(_: Vec<Value>) -> Result<Self, RuntimeErrorKind> {
        Ok(())
    }
}

/// Special case implementation: a single argument doesn't need a tuple wrapper
impl<T0: FromPetit> FromPetitArgs for T0 {
    fn from_petit_args(mut args: Vec<Value>) -> Result<Self, RuntimeErrorKind> {
        let arg0 = get_arg(&mut args, 0)?;
        Ok(arg0)
    }
}

impl_from_petit_args!(T0);
impl_from_petit_args!(T0, T1);
impl_from_petit_args!(T0, T1, T2);
impl_from_petit_args!(T0, T1, T2, T3);
impl_from_petit_args!(T0, T1, T2, T3, T4);
impl_from_petit_args!(T0, T1, T2, T3, T4, T5);
impl_from_petit_args!(T0, T1, T2, T3, T4, T5, T6);
impl_from_petit_args!(T0, T1, T2, T3, T4, T5, T6, T7);
impl_from_petit_args!(T0, T1, T2, T3, T4, T5, T6, T7, T8);
impl_from_petit_args!(T0, T1, T2, T3, T4, T5, T6, T7, T8, T9);

/// Extract an argument from the argument list by index, replacing it with
/// `undefined`. This should be called once per expected arg for a call, so
/// removing the value allows us to get an owned value without any cloning.
fn get_arg<T: FromPetit>(
    args: &mut [Value],
    index: usize,
) -> Result<T, RuntimeErrorKind> {
    let value = if index < args.len() {
        mem::take(&mut args[index])
    } else {
        // If the arg is missing, use undefined instead to mirror JS semantics
        Value::Undefined
    };
    let converted = T::from_petit(value).map_err(|error| {
        RuntimeErrorKind::from(error)
            .context(format!("Error converting argument {index}"))
    })?;
    Ok(converted)
}

/// [`FromPetitArgs`] implementation for native functions that take a `...rest`
/// argument
///
/// ```notest
/// fn f(_: &World, Varargs(values): Varargs) {
///     // ...
/// }
/// ```
///
/// is equivalent to the PetitScript function definition:
///
/// ```norust
/// function f(...values) {
///   // ...
/// }
/// ```
pub struct Varargs(pub Vec<Value>);

impl FromPetitArgs for Varargs {
    /// Extract all remaining arguments
    fn from_petit_args(values: Vec<Value>) -> Result<Self, RuntimeErrorKind> {
        Ok(Self(values))
    }
}

/// Convert native function output to a PetitScript runtime result
///
/// Native functions must return a value implementing `IntoPetitResult`. This
/// trait will convert that output to a uniform result that can be handled by
/// the runtime.
///
/// Blanket implementations are provided for `T where Value: From<T>` and
/// `Result<T, E> where T: IntoPetit, E: Into<RuntimeErrorKind>`. That means
/// you **probably don't need to implement this yourself.** Just implement
/// [`IntoPetit`] for `T` and `From<E>` for [`RuntimeErrorKind`], using
/// [`RuntimeErrorKind::other`].
pub trait IntoPetitResult {
    /// Convert to `Result<Value, RuntimeErrorKind>`
    fn into_petit_result(self) -> Result<Value, RuntimeErrorKind>;
}

impl<T: IntoPetit> IntoPetitResult for T {
    fn into_petit_result(self) -> Result<Value, RuntimeErrorKind> {
        self.into_petit().map_err(RuntimeErrorKind::from)
    }
}

impl<T, E> IntoPetitResult for Result<T, E>
where
    T: IntoPetit,
    E: Into<RuntimeErrorKind>,
{
    fn into_petit_result(self) -> Result<Value, RuntimeErrorKind> {
        match self {
            Ok(value) => Ok(value.into_petit()?),
            Err(error) => Err(error.into()),
        }
    }
}
