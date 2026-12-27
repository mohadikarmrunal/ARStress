# Study backend (Supabase)

The study website stays on GitHub Pages (`gh-pages` branch, `lab.html`). All data goes into a free
Supabase database. Nothing has to run on a lab PC.

What the database does:

- **Login codes.** Each participant gets a code (e.g. `K7Q2M9`) on a slip. The code decides the treatment
  (A–D, balanced) and the session/time slot.
- **Saving.** The page saves after every step of the session and in full at the end.
  If saving fails at the end, the page downloads a backup file on the lab PC.
- **Resuming.** If the browser crashes, the participant types the same code again: finished steps are skipped
  and the interrupted step starts again (an interrupted block restarts from its beginning).
  A code that has completed the study can't be used again.
- **Privacy.** The page uses Supabase's public key. With the rules in `supabase_setup.sql` that key can only
  check a code and add saves. It can't read the code list or anyone's data. Only you, signed in, can.

## One-time setup (about 10 minutes)

1. Done: project **ARStress** (Frankfurt, free plan), URL `https://txhgegxjmdmpxslewhaq.supabase.co`.
   For a new project: create one at supabase.com, region **Frankfurt (eu-central-1)**, then steps 2–4.
   Save the database password somewhere safe (you don't need it for the website).
2. In the project: **SQL Editor → New query**, paste all of `supabase_setup.sql`, press **Run**.
3. **Project Settings → API Keys** (or the **Connect** button): copy the **Project URL** and the
   **publishable key** (`sb_publishable_…`; older projects call it the *anon public* key).
   Put both into `config.js` on the `gh-pages` branch. Never use the *secret* / *service_role* key there.
4. Make the codes, in the SQL Editor:
   ```sql
   select * from public.make_codes(40, 'Mon 12 Jan 09:00');      -- 40 codes, balanced A-D, one slot label
   ```
   Run it again with other slot labels as needed, or edit the `slot` column in the Table Editor.
   Block length per code is 15 minutes unless you pass a third value (e.g. `make_codes(4, 'Pilot', 5)`).
   Export **participants** as CSV to print the slips.

## Looking at the data

Table Editor, then pick one of these and use **Export → CSV** (opens in Excel):

| View | One row per |
|---|---|
| `participant_status` | code: treatment, slot, logins, completed or not |
| `sessions` | session: condition, times, questionnaires, full raw data |
| `boards` | inspected board: block, guidance, time, defects found, earnings … |
| `vas` | stress rating (VAS) |
| `saves` | raw saves: per session the two latest plus the final one (older ones are removed to save space) |

## Test runs

`lab.html?tester` opens the original settings screen without login (saved without a code).
On a screen other than the Fujitsu 24", add `&mmpx=<mm per pixel>` so the boards keep their real size.

## Files

- `supabase_setup.sql` – tables, rules, views, `login` and `make_codes`. Safe to run again after changes.
- On `gh-pages`: `lab.html` (built from `index.html` by `make_lab.py`), `lab.js` (login, saving, resume,
  tracking strips), `config.js` (the two Supabase values).
