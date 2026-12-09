##
##  No: A language for the workers of the world.
##
##  We intend to create a memory safe systems programming language that is
##  simple to learn, pleasant to use, and reliable beyond all measure.
##
##  The language is called No, because it is a rejection of the status quo
##  of programming languge design, that exists in our broken world today.
##  It seems infeasible to update older languages to be more ergonomic,
##  thus developing a new languge seems like the only solution.
##
##  Primarily, we're irritated by,
##  1. Slow compile times that make it impossible for developers to iterate on
##     their design -- Even with optimizations disabled, industrial compiler
##     backends spend an eternity compiling code. That would obviously not be
##     an issue if we were building an optimized relase binary, but it is an
##     annoying hurdle to the developer, if the development builds are also
##     slow.
##
##     While compilation to machine code is a known slow bottleneck, a less
##     discussed issue is with the linking step. Most developers never speak
##     of the immense time required to link an executable binary.
##
##     Thus both compilation and linking steps harm developer productivity.
##
##     Proposed solution (for development builds):
##     - It should be possible to run our code in a fast interpreted mode.
##       Similar to how Python, Javascript, etc. run.
##     - It should be possible to do dynamic dispatch instead of static.
##       Similar to how Swift, Go, pass vtables.
##     Pros:
##     - Instantaneous edit-build-test cycle (expected latency < 0.300 secs)
##     - Improved debugging capabilities as the code runs in an interpreter.
##     - Improved static and dynamic analysis of the code.
##     Cons:
##     - The code would run slow during development (still faster than Python).
##     - We'd need to use libffi to call C libraries (slightly complex).
##
##     Proposed solution (for release builds):
##     - Use LLVM (or QBE) to build an optimized release binary.
##     - Use MUSL libc to build portable static binaries.
##     - Monomorphise dynamic dispatches to static.
##
##  2. Incremental compilation becomes impossible if everything is mutually
##     recursive by default -- In most languages one function can call any
##     other function in existence. This introduces insanely complex cyclic
##     dependencies. Making it nigh impossible to determine easily, what
##     must be recompiled, if something changes in any file.
##
##     This is worsened far more by the introduction of generics, and compile
##     time metaprogramming, that can execute code in out of order fashion.
##
##     Many would oppose, saying that it's possible to determine cycles in such
##     cyclic dependency cases, but doing so requires maintaining a complex
##     graph datastructure in memory. Even then, it is slow. So, for the sake
##     of our own sanity, we consider it impossible, and choose a simpler path.
##
##     We don't have time for complexity. We want lightning fast recompilations.
##
##     And that is only possible when we enforce Direct Acyclic Graph (DAG)
##     based dependencies, and don't waste time chasing cyclic depedency
##     graphs to determine what must be recompiled, after any modification.
##
##     Proposed solution:
##     - Modules, files, functions, everything must be acyclic, by default.
##     - When recursive dependency is necessary, we mark it, explicitly.
##     Pros:
##     - We can parse, typecheck, compile code in a single pass.
##     - Incremental recompilation becomes instantaneous.
##     - We can compile faster than Go and C. (seriously)
##     - Understanding the code becomes easy.
##     Cons:
##     - Users have to write code in a top-to-bottom fashion.
##     - Refactoring may require some extra effort.
##
##  3. Bloated tools (LSPs) that consume Gigabytes of RAM -- Need we say more?
##

import nox/base

when isMainModule:
    echo(bye())
