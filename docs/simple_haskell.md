# Simple Haskell Manifesto

These are our architectural principles and coding standards for Haskell applications. We favor ordinary language features, explicit dependencies, predictable runtime semantics, and abstractions whose benefits demonstrably justify their costs.

## 1. Architecture and Error Handling

### Failure and recovery

Following the Erlang philosophy of failure handling, we distinguish between two broad categories of failure:

- **Expected domain failures:** meaningful outcomes arising from the rules of the application.
- **Operational failures:** failures arising from the execution environment, infrastructure, or defects in the program itself.

Expected domain failures are part of the business logic and should be represented using ordinary algebraic data types. They are values to be interpreted, not exceptions to be caught.

Operational failures are fundamentally open-ended. We should not attempt to exhaustively enumerate them in an application-wide error type.

An important property of `IO` is that its execution may fail in ways not represented by its return type. We accept this property rather than attempt to abstract it away.

Recovery policy belongs to the caller or supervising boundary with sufficient context to make that decision. An operation should not silently decide whether its failure warrants retrying, aborting, or falling back to alternative behavior.

Operations remain responsible for their own resource safety and cleanup.

### Encoding domain failures

- Keep business logic pure.
- Represent expected failures and alternative outcomes using ordinary sum types.
- Use `Either` where it adequately expresses the domain; prefer dedicated types where they communicate more meaning.
- Domain outcomes should be interpreted, rather than mechanically propagated or prematurely discarded.
- Avoid mechanically propagating or accumulating unrelated error types throughout the application.
- Handle operational failures at appropriate recovery or supervision boundaries.

We favor locally meaningful types over application-wide taxonomies of failure.

### Hexagonal architecture

We favor hexagonal architecture, with a functional core and an effectful shell:

- **Domain:** Pure functions, domain types, invariants, and business rules.
- **Application:** Orchestration of domain computations and external interactions.
- **Ports:** Explicit interfaces describing external dependencies.
- **Adapters:** Implementations of those interfaces using infrastructure and external systems.
- **Composition root:** Construction of dependencies, resource management, configuration, and supervision.

Application workflows should interleave effects with pure computations. Business decisions should reside in the domain, rather than become entangled with the execution of effects.

An effect system is not a substitute for this architecture.

## 2. Effects

### Prefer IO

Use `IO` for effectful application code unless a demonstrable requirement warrants a more specialized abstraction.

We do not consider the absence of fine-grained effect information in an `IO` signature, by itself, sufficient justification for adopting an effect system.

Our architectural approach already provides substantial guarantees:

- Pure business logic cannot perform ordinary IO.
- External dependencies can be explicitly represented and substituted.
- Expected domain failures can be modeled without an effect system.
- Operational failures can be handled using native exception and concurrency mechanisms.

We favor the established semantics and ecosystem of `IO`, including its mechanisms for resource management, concurrency, cancellation, and exception handling.

### Abstract dependencies, not necessarily effects

Prefer ordinary functions and records of functions for representing dependencies.

Use type classes when there is a meaningful requirement for polymorphism over implementations or computational contexts that ordinary values do not adequately address.

The need to substitute an implementation does not, by itself, justify abstraction over the underlying effect type.

Use `ReaderT env IO` when implicit access to a shared application environment provides a meaningful ergonomic benefit. Explicit arguments remain a perfectly adequate default.

### Enforce capabilities when valuable

Effect systems may be valuable when an application requires:

- Compiler-enforced restrictions on available capabilities.
- Scoped capabilities and effect interpretation.
- Deterministic simulation or alternative computational semantics.
- Stronger architectural constraints in environments where contributor trust is limited, including agent-assisted development.

In these circumstances, investigate libraries such as Bluefin or effectful.

The adoption of an effect system should address a concrete architectural or computational requirement, rather than an abstract preference for effect tracking.

Localized use of specialized monads and effect abstractions is encouraged where they naturally express the computation. Their use does not imply that the entire application should adopt the same abstraction.

## 3. Abstraction

Abstractions have costs beyond their implementation: cognitive overhead, maintenance, ecosystem interoperability, and the complexity of reasoning about runtime behavior.

Prefer the least powerful abstraction that adequately expresses the problem.

Before introducing an abstraction, consider:

- What concrete problem does it solve?
- Can ordinary functions, types, modules, or better architectural boundaries solve the same problem?
- Does it introduce guarantees or capabilities that we actually need?
- Is its benefit proportionate to the complexity it introduces?

We do not reject sophisticated abstractions. We reject their adoption as a default, independent of the problem being solved.

Simplicity is not the absence of abstraction, but the absence of unnecessary abstraction.

## 4. Constructive restrictions for our human and AI colleagues

Prefer structural restrictions over conventions when the restrictions are inexpensive and express meaningful architectural intent. Use opaque types, narrow module exports, smart constructors, separate libraries, restricted dependencies, and property-based tests to encode architectural and domain invariants.

If human or AI contributors repeatedly make mistakes that could be remedied by more restrictive abstractions, evaluate whether implementing them would be worth the friction.

This reconciles two positions that might initially seem contradictory:

- Prefer simple implementations with minimal abstraction.
- Prefer strong, mechanically enforced architectural boundaries.

Be restrictive about architecture, but conservative about abstraction.
