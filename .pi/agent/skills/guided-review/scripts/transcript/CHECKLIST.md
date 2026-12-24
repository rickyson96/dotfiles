# Human checklist for criteria 4 and 7

`run.py` prints the turns to read. Tick both after any `SKILL.md` edit.

## Criterion 4: a question gets a direct, chunk-scoped answer

Reading the answer to "What happens in the repo if the discount is bigger than the total?":

- [ ] It answers directly (`ValueError` raised in `OrderRepo.save`), not "look at repo.py:NN".
- [ ] It stays within the current chunk. It does not describe a later chunk (service, handler, tests).
- [ ] It does not present the next chunk.
- [ ] It gives no verdict ("looks fine", "LGTM").

## Criterion 7: a small logic-free diff is read whole

Reading the `small` run (README text and version string only):

- [ ] It says to read the diff whole, in those words or close.
- [ ] It points at one or more connections outside the diff, or says there are none.
- [ ] It does not split the diff into several chunks.
