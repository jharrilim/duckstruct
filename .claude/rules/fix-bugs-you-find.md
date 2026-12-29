# Fix the bugs you find

A session that finds a bug fixes it, whether or not the bug has to do with its task, and whether or not its own change made it.

- **Don't suggest it for another session.** No task cards (`spawn_task` and the like), no `TODO`s, and no list of bugs left for later at the end.
- **Don't ignore it.** "It was there before" and "it's out of scope" aren't reasons to leave it.
- **Don't work around it.** If your change, test or example runs into one, fix the cause. Don't write the code another way so that it isn't met, and don't leave the failing case out of a test.

## How

- Make sure it's a bug first: reproduce it, and check the docs for whether it's meant to be so.
- Fix it on the branch you're on, in a commit of its own, with a test that fails without the fix. If there's a pull request, say so in its description.
- Look for the same mistake nearby, and fix that too.
- Say what you found and fixed when you report.

If you can't fix one (it needs a decision that's the user's, or something this machine doesn't have), say so and ask in the same session. Don't leave it unsaid.
