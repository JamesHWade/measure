# native readers enforce the same single-record manifest syntax

    Code
      writeLines(paste(profile, names(messages), messages))
    Output
      scalar duplicate Bundle manifest has duplicate fields.
      scalar second_record Bundle manifest is not a single fixed DCF record.
      scalar non_ascii Bundle manifest must contain only ASCII fields.
      scalar nul Bundle manifest is empty or malformed.
      scalar missing Bundle manifest has missing, duplicate, or unknown fields.
      scalar extra Bundle manifest has missing, duplicate, or unknown fields.
      scalar malformed Bundle manifest is not a single fixed DCF record.
      scalar version Unsupported measure-record bundle version.

---

    Code
      writeLines(paste(profile, names(messages), messages))
    Output
      nd duplicate Bundle manifest has duplicate fields.
      nd second_record Bundle manifest is not a single fixed DCF record.
      nd non_ascii Bundle manifest must contain only ASCII fields.
      nd nul Bundle manifest is empty or malformed.
      nd missing Bundle manifest has missing, duplicate, or unknown fields.
      nd extra Bundle manifest has missing, duplicate, or unknown fields.
      nd malformed Bundle manifest is not a single fixed DCF record.
      nd version Unsupported measure-nd bundle version.

---

    Code
      writeLines(paste(profile, names(messages), messages))
    Output
      acquisition duplicate Bundle manifest has duplicate fields.
      acquisition second_record Bundle manifest is not a single fixed DCF record.
      acquisition non_ascii Bundle manifest must contain only ASCII fields.
      acquisition nul Bundle manifest is empty or malformed.
      acquisition missing Bundle manifest has missing, duplicate, or unknown fields.
      acquisition extra Bundle manifest has missing, duplicate, or unknown fields.
      acquisition malformed Bundle manifest is not a single fixed DCF record.
      acquisition version Unsupported measure-acquisition bundle version.

