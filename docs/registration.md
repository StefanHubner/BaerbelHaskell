# Bärbel registration

The portal is available in English and German. The account’s voice and default call language are separate settings. Bärbel can start in English, German, French or Spanish.

## Signup

1. **Choose Standard or Pro.** Standard uses a shared number. For Pro, choose a dedicated number in the UK, Germany or Austria. A UK area code is optional.
2. **Enter your name and phone number.** Choose the country of the phone you’ll call from. The portal sends a six-digit code by text or reads it out on a call. UK landlines receive a call automatically. You can also request a spoken code.
3. **Verify your email address.** Enter the second six-digit code sent to your personal email. This address receives account messages and task reports.
4. **Review the payment and subscribe.** Revolut’s card form shows the amount due today and the recurring charge. Payment confirmation activates Standard. Pro customers see their requested prefix while the operator sets up the dedicated number.

The [signup countries](../config/global.yaml) cover the UK and the EU/EEA. The signup form displays prices in pounds for UK phone numbers and euros elsewhere. The dedicated number country is a separate choice. The [call policy](task-matrix.md#call-policy) explains which destinations each plan supports.

## After signup

Sign in with the registered phone and a fresh code. The account page lets you resume an unfinished signup, check the access number and manage your Bärbel email address. You can choose a mailbox username once. Verify a new personal email address before it replaces the old one.

Active customers can choose a voice and default language and manage their [contacts](address-book.md). Standard customers can verify a replacement phone by SMS. For a dedicated line, contact the operator to change the phone. Enterprise customers can connect Gmail, Calendar and Google Contacts separately. Protected Gmail actions use a separate keypad PIN.

## Subscription and account

**Cancel subscription** stops renewal. You keep paid access until the date and time shown on the account page. The confirmation email shows the time in UTC. If a renewal payment fails, service stops at the last paid boundary and resumes if payment succeeds. You can still sign in after service ends.

**Delete account** ends service immediately, including any remaining paid time. It removes your registration, contacts and settings and releases any dedicated number. You can register again with the same phone. For Enterprise or an operator-created account, contact the operator.

[Registration backend and API](registration-backend.md) · [Billing and expiry](registration-backend.md#revolut-card-payments)
