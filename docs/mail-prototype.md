# Bärbel mail prototype

The phone assistant long-polls the existing SES notification queue. It indexes eligible SMTP envelope recipients in the account SQLite database and fetches plain-text MIME from S3 when an authenticated owner asks to read a message. The portal shows each active account's generated Bärbel address. The owner can replace the generated username once. The portal checks availability when the owner saves it. Personal email verification uses the same SES credentials and its own sender address.

Owners can ask Bärbel to list or read messages over the telephone. An explicit instruction to send, reply or forward submits one plain-text email from **Bärbel** at that account's assigned address. The existing PIN gate applies to calls with a PIN. The default limit is ten SES submissions per account per UTC day. The mail index lists the last seven days. S3 retention is managed by the existing bucket lifecycle.

## Enable on the miniserver

Install the distro package that provides `libgmime-3.0.so.0` so the Haskell service can parse MIME. On Debian 13 the package is `libgmime-3.0-0t64`.

Add these settings to the existing `installation.environment` section of the private `/etc/phone-assistant/global.yaml`, alongside `OPENAI_API_KEY`. Leave the existing keys and database path in place.

```yaml
AWS_REGION: eu-west-2
BAERBEL_MAIL_ENABLED: 'true'
BAERBEL_MAIL_DOMAIN: baerbel.io
BAERBEL_MAIL_BUCKET: wechselspiel-baerbel-mail
BAERBEL_MAIL_QUEUE_URL: https://sqs.eu-west-2.amazonaws.com/904033610562/baerbel-mail-inbound
BAERBEL_MAIL_FROM: verification@baerbel.io
BAERBEL_MAIL_MAX_SENDS_PER_DAY: '10'
```

Set `AWS_ACCESS_KEY_ID` and `AWS_SECRET_ACCESS_KEY` in the same section. Add `AWS_SESSION_TOKEN` for temporary credentials. Use an SES-verified sender for `BAERBEL_MAIL_FROM`. While the SES account is in the sandbox, also verify the destination personal address in SES in `eu-west-2` before requesting the Bärbel verification code. Both services share the private global config, which deployment installs with mode `0600`. Keep `BAERBEL_MAIL_ENABLED: 'false'` to disable the worker and mail tools.

Build with `make -C baerbel stage`. Once the release is staged, run the usual `make -C baerbel install` from the workspace root. Check startup and call progress on the miniserver with `sudo journalctl -u phone-assistant.service -g 'mail_|outbound_call_' -n 30 --no-pager`. The Haskell service logs worker and call outcomes without email addresses, transcripts, or credentials.

## Live smoke test

1. Sign in to an active test account in the portal and copy its Bärbel address. Startup backfills missing aliases, so this step also works for existing accounts.
2. Send a message from a normal email client to the Bärbel address. Check the SES S3 delivery and look for `mail_notification_indexed` in the journal.
3. Call Bärbel as that owner. Ask for recent mail and a summary of the test message.
4. Ask Bärbel to send a short email to a verified SES sandbox destination. Verify receipt and the Bärbel sender name in the mail client. [Amazon SES sandbox](https://docs.aws.amazon.com/ses/latest/dg/request-production-access.html)
5. Restart the phone assistant and check that the inbox still lists the test message once and an ordinary phone call still works.

Automated checks run through `make -C baerbel test` and use recorded notification fields, fixture messages and mocked AWS HTTP calls.

## Email-triggered test scenarios

Verify `stefan@hubner.info` as the personal email in the portal and send your request from that address to the account’s Bärbel inbox. Bärbel checks that the From header and envelope sender both match the verified address. It accepts SES DMARC PASS or SES DMARC GRAY with SPF PASS, which authenticates the matching From domain when the sender has no enforcing DMARC policy. The Responses API interprets the subject and plain-text or HTML email body. It uses the same configured web-search tool as the phone assistant and replies only when the email asks for help. You can write in ordinary language.

The verified sender can give Bärbel a destination number or a contact name. Asterisk connects the answered call to Bärbel over AudioSocket. She introduces herself by name, says who she’s calling on behalf of, and asks whether now is a good time. Once she’s done, she thanks the recipient and hangs up. The recipient’s words stay in memory for the email reply. [Asterisk Originate](https://docs.asterisk.org/Latest_API/API_Documentation/AMI_Actions/Originate/)

Outbound mail calls use the account’s assigned Bärbel number and its SIP identity. Standard accounts use the shared identity. Task replies include a formatted email and a plain-text version.

To set up outgoing calls for a dedicated line, run `make -C baerbel install OUTBOUND_SIP_ACCOUNT=stefan` with the account ID and enter the outgoing A&A SIP password when prompted. Asterisk uses the assigned Bärbel number as the outbound SIP username and the outgoing password stored in the private SQLite database.

| Scenario | Test email | Expected result |
| --- | --- | --- |
| Weather | Send “I'm cycling around Bristol tomorrow. Will I need waterproofs?” to the account's assigned Bärbel address. | Bärbel uses web search for the requested date and place and replies with the forecast and source. |
| Outbound call | Send “Ring my linked mobile, ask if I'm working Saturday, and email me the answer.” | Bärbel makes one call and emails a summary of the answer or the outcome if the call could not connect. |

Bärbel replies from its assigned address to the verified personal address. Replaying the same SES message must produce no second call or reply. One SQLite receipt per message and action is enough for duplicate prevention. If Asterisk or SES times out after submission, report the result as unknown and keep the receipt. The prototype needs no task history or conversation state for these two tests.

To use `stefan.hubner@baerbel.io`, enter `stefan.hubner` under **Bärbel email** on the Account page. If someone has already claimed it, choose another username.
