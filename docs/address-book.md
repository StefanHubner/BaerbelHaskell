# Address book

Every active account has a **Contacts** section with saved names and phone numbers, **Add contact**, and **Import vCard**.

## Contacts and import

- PostgreSQL stores each contact’s display name, phone number, and optional label under the owning account. A contact can have several numbers.
- The portal accepts `.vcf` files containing one or more vCards. Import and manual entry use the same number validation. Import reports how many entries were added, caught as duplicates, or skipped. [vCard specification](https://www.rfc-editor.org/rfc/rfc6350)
- The signed-in routes are `GET /api/me/contacts`, `POST /api/me/contacts`, and `POST /api/me/contacts/import`. The portal session supplies the account and the existing origin check protects writes.

## Use the same lookup in both channels

- For calls requested by email, Bärbel can use the number the verified sender supplies or resolve a saved name. Ambiguous names or numbers prompt clarification. The account’s assigned SIP number is the caller ID, and the outbound runner returns the conversation summary.
- During a phone call, the existing contact tool uses the address book when the caller asks to be put through by name. The existing route and permission checks still apply.
- For incoming screening, Bärbel uses the presented number to find a saved name. Hidden numbers and ambiguous matches use the normal unknown-caller flow.
- Enterprise accounts with Google Contacts connected can search Google when the address book has no match.
