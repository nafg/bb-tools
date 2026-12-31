<!--
The questions asked about each commit before it is made. The plugin reads this file each time, so a change applies at once.

A `#` heading says what the questions below it are about. They are only asked of a commit that has such a thing:
definitions, comments, tests, commit (every commit) or message (every commit).

A `##` heading is a question: its id and a title. The `models` line under it says which model and effort answers it, and then which to turn to
when one gives no answer. The questions under one heading that have the same models are asked together, in one run.
-->

# definitions

## C1 Is each new definition worth having?
models: haiku low, gpt-6-luna low

For each new function, method, class, object, wrapper or parameter, and each piece of code newly moved into one: which of these reasons does it meet?

- Repetition: it is used in several places in this tree. Name them.
- It hides a decision that is likely to change. Name the decision.
- It makes a mistake impossible. Show that it is the only way in.
- It names code that would be hard to read in place. Quote that code.

None of them is a fail. Symmetry, looks, and callers that don't exist yet are not reasons. Something the framework or a library requires, a data type, and an entry point need no reason.

## C2 Is anything defined a second time?
models: haiku low, gpt-6-luna low

Does code elsewhere in this tree already do what a new definition does, or already hold the fact it holds, so that there are now two sources of truth? Search for it.

## N1 Is each definition where it belongs?
models: haiku low, gpt-6-luna low

Is each new definition nested where its family is, or where its only user is? Does its name leave out what the scope around it already says?

## N2 Does each name say what the thing is?
models: haiku low, gpt-6-luna low

Would the name of each new definition tell a reader who hasn't seen its code what it is? Could that reader take it for something else that this code also has?

# comments

## K1 Is each comment needed?
models: haiku low, gpt-6-luna low

Would a careful reader of the code as it is be misled or surprised without the comment? If not, that is a fail. A doc comment is also needed when it says something about the contract that the name and the types don't.

## K2 Does each comment make sense by itself?
models: haiku low, gpt-6-luna low

Does it make sense to someone who never saw the earlier code, or the conversation that led to the change?

## K3 Could the code say it instead?
models: haiku low, gpt-6-luna low

Could a name, a type, or a different arrangement of the code say what the comment says, at no greater cost to the reader?

## K4 Is each comment true?
models: sonnet low, gpt-6-luna low

Is a claim in it false of this tree? Check each one. Look for a counterexample to words such as "only", "every" and "never".

It is a fail only if you can show the place in this tree, or run the git command, that proves the claim wrong. A true claim that leaves something out, or that something outside this code could upset, is a pass.

## K5 Is each comment about the code beside it?
models: haiku low, gpt-6-luna low

Is it about the code next to it, and not about its callers, other modules, or a library in general? A doc comment says only what the thing itself promises.

# tests

## T1 What would each test catch?
models: haiku low, gpt-6-luna low

What concrete wrong outcome does the test guard against, and what plausible mistake would cause that? A deliberate edit is not a mistake, and neither is just undoing this change. If there is none, or the assertion only repeats what the code says, that is a fail.

## T2 Is each test worth its cost?
models: haiku low, gpt-6-luna low

Is it worth reading, maintaining and running, given how likely and how bad that outcome is, and what the types and the other tests already cover?

## T3 Does each test show what its name says?
models: gpt-6-luna low, haiku low

For each word of the test's name, with the suites around it: which assertion shows it? A word that nothing shows is a fail, and so is something checked that the name leaves out.

## T4 Is each test at the right level?
models: haiku low, gpt-6-luna low

Does it test the worry at the worry's own level, in the file named for the code that would have to be fixed, and with no more machinery than the worry needs?

## T5 Could something broken still pass?
models: gpt-6-luna low, haiku low

What plausible broken implementation would still pass the test? It is a fail if there is one that the test's name says it would catch.

# commit

## C3 Is anything left over?
models: haiku low, gpt-6-luna low

Did this commit leave behind something that is no longer needed: dead code, an unused import, or a definition with one user left and no other reason to exist? For whatever it removed or stopped using, search the tree for what is left. Count only what this commit made so.

## D1 Does the commit do one thing?
models: haiku low, gpt-6-luna low

State in one sentence the one thing it does. Is anything in the diff a second thing, which could be a commit of its own?

## D2 Is every part of it needed?
models: haiku low, gpt-6-luna low

List the parts of the diff that its one thing doesn't need. For each: what does it make simpler, and is that worth what it adds to the review? A part that isn't worth it is a fail.

## D3 Is everything that describes the code still true?
models: gpt-6-luna low, haiku low

Are the documentation, names, comments elsewhere, and tasks under `backlog/` that describe the changed code updated in this same commit? Search for what still refers to what it removed, renamed or gave another meaning. Count only what this commit made stale. It is also a fail if all the commit does is update what an earlier commit should have.

## D4 Is the commit worth making?
models: haiku low, gpt-6-luna low

Would you object if this commit weren't made at all, or did only its smallest useful part? Say what would be so bad. If nothing, that is a fail.

# message

## M1 Does the subject say what the change is?
models: gemini-4-neon low, haiku low

Does the first line say what the change is, as opposed to why it was made or what it leads to, with a verb and a type that fit the diff? Follow the repository's own way of writing them; `git log` shows it.

## M2 Is the message clear by itself?
models: gemini-4-neon low, haiku low

Reading only the message, can you say what happened before, what happens now, and why the change was worth making?

## M3 Is the message true and complete?
models: sonnet low, gpt-6-luna low

Take the statements one at a time, including what it says about code the commit doesn't touch, and check each against the tree. Is one of them false? Is a substantial part of the diff not mentioned at all?

A statement is false only if you can show the place in this tree that proves it wrong, for a reader who takes it in its ordinary sense. A message leaves details out on purpose, so a true statement that doesn't give every case is a pass.

## M4 Is the tense right?
models: gemini-4-neon low, haiku low

Is what happened before the change in the past tense, and what happens after it in the present, with no commands in the body? The first line is a command by custom.

## M5 Does the list lead through the change?
models: gemini-4-neon low, haiku low

The list near the end of the message says what each part of the change does. Does it make clear which part achieves the purpose, and how each of the others is connected to that?
