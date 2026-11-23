package ch.jevans.sc4menu.managed

/** Root observation runs before ordering; the Session guard encloses only final rename. */
private[sc4menu] final class ManagedProjectReplacementAuthority private[managed] (
    private[managed] val prepareReplacement: () => Boolean,
    private[managed] val replaceIfCurrent: (() => Unit) => Boolean
)
