From the lead, 23 December, 08:52. Please read this, delete the file, and do not commit it.

- I ended your `fuzz-running-z8.exe group 141 400 -tame -large -seconds=150` (pid 94863): it had 11 GB of memory and was growing, five
  minutes after it began, and the disk had already been full once this morning through the swap file. By its stack it was not in Burrow
  but in the program's own making of a smaller case (`List.mapi`, `List.filteri` over all documents). So `group` has no result for seeds
  141 to 400 with `-large`: run it again with a limit on what a round may take (fewer documents, or halves instead of single documents
  taken out, and the time limit asked for in the shrinking as well). The other names in `many.sh z8` go on.
- `3cf5c8f` is merged into `night/planner`, as is everything of kernel, limits, kinds, binary and results up to 08:45. Please fetch and
  merge before you hand over.
