import re

def extract_year(entry):
    """Extracts the year from a BibTeX entry."""
    match = re.search(r'year\s*=\s*\{?(\d{4})\}?', entry)
    return int(match.group(1)) if match else float('inf')

# Read the .bib file
with open("tf.bib", "r", encoding="utf-8") as f:
    bib_content = f.read()

# Split entries (assuming entries are separated by a newline and start with '@')
entries = re.split(r'\n(?=@)', bib_content)

# Sort entries by extracted year
sorted_entries = sorted(entries, key=extract_year)

# Write the sorted .bib file
with open("tf_sorted.bib", "w", encoding="utf-8") as f:
    f.write("\n".join(sorted_entries))

print("Sorted articles in 'tf.bib' by year saved as 'tf_sorted.bib'.")
