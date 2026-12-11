# Task matrix (parked)

Parked on 2026-12-11 until the code overhaul (pass 1, steps 1–8) is finished and deployed. Nothing here is built yet.

## Idea

Every task the owner gives Bärbel takes the same path: an **input** asks for **work** done on the owner's behalf, and the result goes back through an **output**. Any combination is allowed if the account's plan permits it.

| Input | Work | Output |
|---|---|---|
| owner call | lookup (answer from tools) | SMS |
| inbound mail | errand (Bärbel calls someone) | call to the owner |
| meeting summary | send (mail or text for the owner) | mail |

`Plan = Standard | Pro | Enterprise`. Enterprise becomes a plan instead of a separate flag.

## Steps

1. **Task model in Core.**
   - `Input = Call | Mail | Summary`, `Work = Lookup | Errand | Send`, `Output = Sms | Call | Mail`.
   - `permitted :: Plan -> Input -> Work -> Output -> Bool` as one table.
   - `planTask :: Account -> Request -> Result Task`, including the order in which outputs are tried.
   - The abroad rules per plan are decided here, not in the task code. Proposals are in `../todo.md`.
2. **One executor.**
   - Tasks live in a Postgres table, so they survive a restart and mail polling no longer blocks.
   - Each step runs at most once, through one receipts table.
   - One rule for outcomes that are unknown.
   - The report goes out through the chosen output, with a fallback: a failed report call falls back to mail or SMS.
   - Usage is metered in one place.
3. **Rewire the entry points.**
   - The owner's `task_delegate`, inbound mail, the note-taker's summary and screening messages all create task requests.
   - Portal codes and PIN texts are system messages: they keep using the channels directly.
4. **Fix the bugs found while tracing.** Pin each one with a failing test first.
   - `task_delegate` errands are rejected by `authorizeSend`, which matches English command words.
   - Errand calls ignore the put-through restriction.
   - Failed report calls are logged as accepted.
   - `email_sent` is overcounted.
   - Backend usage is not recorded on outbound calls.
   - Accounts added after startup get no mail or task tools.
   - The errand route is discarded.
   - The meeting summary can place calls.
   - `planKeys Standard` is dead.

## How we know it works

- A table test over every plan × input × work × output.
- Executor tests with fake ports: restart, fallback, running a step only once, unknown outcome.
- Real runs: a phone errand, a mail task, an SMS report, and a report call that falls back.

## Where things are today

- The phone's `task_delegate` and inbound mail both reach `MailTasks.runTask`. It makes a Responses request, then may place an errand call (`OutboundCall`), then reports by SES mail or by a report call.
- Dictated notes and meeting summaries go out through the account’s Bärbel mailbox via SES. Screening messages go out only by SMS.
- Plan checks are spread over several modules, and Enterprise is enforced only in SQL. Mail, `task_delegate` and web search are not gated by plan at all.
