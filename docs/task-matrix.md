# Task matrix

## Call policy

The plan settings in `rules.plans` govern both email and telephone tasks. `Core.Call.forErrand` checks each validated destination against the account's own A&A line. The international warning applies only when putting an Enterprise owner through abroad.

| Plan | Direct calls | Errand destinations | Errand conversation limit |
|---|---|---|---|
| Standard | None | None | — |
| Pro | Domestic, found during this call | Domestic and signup countries from `portal.countries` | 90 seconds domestically, ten minutes abroad |
| Enterprise | Domestic and international | Worldwide | 90 seconds |

Report calls go to the owner's registered number and have a 90-second limit. A Pro errand to France from a UK line can run for ten minutes. Asking Bärbel to connect the owner directly to that same number returns `calls_abroad_not_in_plan`.

## How a task runs

An email and a spoken request both reach `Runtime.MailTasks.runTask`. Email requests default to email reports. Spoken requests default to a call back. The owner can choose the other channel where the plan permits it. Standard always reports by email.

| Decision | Functions | Behaviour |
|---|---|---|
| Apply the plan | `Core.Accounts.accountSettings`, `accountConfig` | Enterprise overrides Pro. `PHONE_ASSISTANT_TASK_CALLS` selects `none`, `signup` or `any`. `PHONE_ASSISTANT_CALLS_ABROAD` governs direct calls in `Core.Routing.selectRoute`. |
| Accept an email | `Core.Mail.authenticatedFrom`, `Runtime.Store.Mail.taskOwner`, `Runtime.MailTasks.emailCommand` | The sender must match the verified owner of exactly one eligible recipient account. |
| Accept a spoken errand | `Runtime.Mail.ownerTool`, `Core.Mail.useInstruction`, `Runtime.MailTasks.phoneCommand` | `task_delegate` must quote the start of the current unused instruction. `Core.Mail.authorizes` checks English task verbs separately from email-send verbs. |
| Choose work | `Runtime.MailTasks.runTask`, `Core.Mail.mailTurn` | The task model can reply or request one `mail_call` if permitted. A meeting summary gets no tools and emails the transcript and summary. |
| Reserve the action | `Runtime.MailTasks.runMailTurn`, `Runtime.Store.Mail.reserveMail` | An account and action ID identify the reservation. Replaying a reserved request cannot start another errand or report. |
| Choose the number | `Runtime.MailTasks.destination`, `Core.AddressBook.contactDestination`, `Core.MailTask.taskNumber` | A named contact must resolve to one number. All errand numbers pass the same phone validator. |
| Prepare the call | `Core.Call.forErrand`, `forParty`, `Core.Session.outboundConversation` | Apply the plan and duration. The requested language takes precedence over the destination prefix, then the owner's default. It governs the greeting, instructions and farewell. |
| Call and report | `Runtime.OutboundCall.placeOutboundCall`, `Runtime.MailTasks.runMailTurn`, `Runtime.MailAWS.submitAccountMail` | The task model receives the call outcome and transcript with no further tools. The owner gets a report in their default language via SES or a report call. |

The `mail_task_reply` event distinguishes the errand outcome in `operation` from delivery in `result`. A report call logs its call status. An email counts as sent when SES accepts it. Dictated owner notes use [direct SES delivery](mail-prototype.md#notes-and-transcripts). Screening messages use SMS.

## Checks

`MailSpec.checkTaskMatrix` checks the plan rules and timeouts. `checkPhoneTask` exercises a Pro errand to Austria and a report call. `checkCall` exercises an email asking for a German conversation with a UK contact. These tests simulate calls.

## Proposals outside the current policy

- Model Enterprise as a separate plan. Define a permission table over input (call, email, meeting), work (lookup, errand, send) and output (text, call, email).
- Persist queued work in PostgreSQL so it can resume after restart. Give each step a receipt and define how to handle an unknown outcome. Phone tasks currently queue in memory and incoming email tasks run during polling.
- Consider SMS reports and fallback delivery after a failed report call. Keep portal verification and PIN texts separate. Cover each permitted combination, restart, duplicate delivery and fallback in tests before enabling these paths.
