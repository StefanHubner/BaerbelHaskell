# Bärbel mail and task delivery

The phone assistant long-polls the existing SES notification queue. It indexes eligible SMTP envelope recipients in the PostgreSQL database and fetches plain-text MIME from S3 when an authenticated owner asks to read a message. The portal shows each active account's generated Bärbel address. The owner can replace the generated username once. The portal checks availability when the owner saves it. Personal email verification uses the same SES credentials and its own sender address.

Owners can ask Bärbel to list or read messages over the telephone. An explicit instruction to send, reply or forward submits one plain-text email from the account's assigned address. The `mail_*` tools use the account's PIN when configured. The default daily limit is 100 reservations per account per UTC day, including tasks. The inbox lists the last seven days. The bucket lifecycle controls S3 retention.

## Notes and transcripts

`Runtime.Mail.sendNote` sends dictated notes from the account's baerbel.io address through SES to the owner's verified address. The summary goes in the body and the selected transcript in `note-transcript.txt`. A durable receipt prevents a second send after an interruption. Enterprise Gmail remains available for separate Gmail actions.

An Enterprise meeting summary runs as an email-only task with no tools. It attaches `meeting-transcript.txt`. An ordinary errand uses the conversation to prepare a report. The phone assistant saves no new call audio. Admins can read retained [call transcripts](features.md#call-transcripts) in the portal.

## Forwarding

Forwarding aliases share a PostgreSQL receipt per SES bucket and message ID. A worker reserves the receipt before submitting to SES. Acceptance lets SQS redeliver the notification without sending another copy. A definite rejection releases the reservation for a retry. If SES may have accepted the message, the worker records `uncertain`, logs the message ID and acknowledges the notification. A concurrent worker leaves an active reservation in the queue and continues with other messages. A pending reservation expires after one SQS visibility window. On redelivery after expiry, the worker reports an unknown outcome and acknowledges the notification. The receipt suppresses further submissions while the outcome is unknown. The original sender can still record a late acceptance or release the reservation after a definite rejection.

## Enable on the miniserver

Install the distro package that provides `libgmime-3.0.so.0` so the Haskell service can parse MIME. On Debian 13 the package is `libgmime-3.0-0t64`.

The release defaults in `config/global.yaml` enable mail for baerbel.io in `eu-west-2` and set `BAERBEL_MAIL_FROM` and `BAERBEL_MAIL_MAX_SENDS_PER_DAY`. The private `installation.environment` in `/etc/phone-assistant/global.yaml` supplies the bucket and queue alongside the existing credentials.

```yaml
BAERBEL_MAIL_BUCKET: wechselspiel-baerbel-mail
BAERBEL_MAIL_QUEUE_URL: https://sqs.eu-west-2.amazonaws.com/904033610562/baerbel-mail-inbound
```

Set `AWS_ACCESS_KEY_ID` and `AWS_SECRET_ACCESS_KEY` in the same section. Add `AWS_SESSION_TOKEN` for temporary credentials. Use an SES-verified sender for `BAERBEL_MAIL_FROM`. While the SES account is in the sandbox, also verify the destination personal address in SES in `eu-west-2` before requesting the Bärbel verification code. Both services share the private global config, which deployment installs with mode `0600`.

Build with `make -C baerbel stage`. Once the release is staged, run the usual `make -C baerbel install` from the workspace root. Check startup and call progress on the miniserver with `sudo journalctl -u phone-assistant.service -g 'mail_|outbound_call_' -n 30 --no-pager`. Mail worker events record outcomes. The service journal also contains owner-call dialogue.

## Live smoke test

1. Sign in to an active test account in the portal and copy its Bärbel address. Startup backfills missing aliases, so this step also works for existing accounts.
2. Send a message from a normal email client to the Bärbel address. Check the SES S3 delivery and look for `mail_notification_indexed` in the journal.
3. Call Bärbel as that owner. Ask for recent mail and a summary of the test message.
4. Ask Bärbel to send a short email to a verified SES sandbox destination. Verify receipt and the Bärbel sender name in the mail client. [Amazon SES sandbox](https://docs.aws.amazon.com/ses/latest/dg/request-production-access.html)
5. Restart the phone assistant and check that the inbox still lists the test message once and an ordinary phone call still works.

Run `make -C baerbel check` for HLint, tests and Haskell Language Server diagnostics. The mail tests use fixture messages, simulated calls and mocked AWS requests.

## Email-triggered test scenarios

Send a request from the test account's verified personal address to its Bärbel inbox. The From header and envelope sender must match that address. Bärbel accepts SES DMARC PASS or SES DMARC GRAY with SPF PASS. The task model reads the subject and plain text, falling back to text extracted from HTML. It uses the same configured web search as the phone assistant. A message with no request gets no reply.

On Pro and Enterprise, the verified sender can specify a destination number or a contact and choose the language for the greeting, conversation and farewell. Asterisk connects the answered call to Bärbel over AudioSocket. The report uses the owner's default language. [Task policy and examples](task-matrix.md)

Outbound task calls use the account’s assigned Bärbel number and its SIP identity. Standard tasks only report by email. Email reports include formatted and plain-text versions.

To set up outgoing calls for a dedicated line, run `make -C baerbel install OUTBOUND_SIP_ACCOUNT=stefan` with the account ID and enter the outgoing A&A SIP password when prompted. Asterisk uses the assigned Bärbel number as the outbound SIP username and the outgoing password stored in the PostgreSQL database.

| Scenario | Test email | Expected result |
| --- | --- | --- |
| Weather | Send “I'm cycling around Bristol tomorrow. Will I need waterproofs?” to the account's assigned Bärbel address. | Bärbel uses web search for the requested date and place and replies with the forecast and source. |
| Pro or Enterprise errand | Send “Ring my linked mobile, ask in German if I'm working Saturday, and email me the answer.” | Bärbel makes one call in German and emails the answer or call outcome in the owner's default language. |

Replaying a reserved SES request must produce no second call or reply. If Asterisk or SES times out after submission, keep the reservation and treat the result as unknown. The 900-second task deadline allows time for a ten-minute errand and a separate report call. SQS hides the notification for 960 seconds to allow acknowledgement.
