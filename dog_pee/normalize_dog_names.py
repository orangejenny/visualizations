import csv
from Levenshtein import distance as levenshtein

# Read AKC breeds (first column is the index/breed name)
with open('akc-data-latest.csv') as f:
    reader = csv.reader(f)
    next(reader)  # skip header
    akc_breeds = [row[0] for row in reader if row[0]]

akc_lookup = {b.lower(): b for b in akc_breeds}

FALLBACK_BREED = 'Mixed Breed or Unknown'

# Read Cambridge dogs
with open('Unique_Dogs_of_Cambridge_20260406.csv') as f:
    reader = csv.DictReader(f)
    fieldnames = reader.fieldnames
    rows = list(reader)

unique_breeds = {row.get('Dog_Breed', '').strip() for row in rows if row.get('Dog_Breed', '').strip()}
needs_review = sum(1 for b in unique_breeds if b.lower() not in akc_lookup)
print(f"{needs_review} of {len(unique_breeds)} unique breeds need review.")

cache = {}

index = 1
for row in rows:
    if row.get('Dog_Breed_Normalized'):
        index = index + 1
        continue
    breed = row.get('Dog_Breed', '').strip()
    if not breed:
        row['Dog_Breed_Normalized'] = ''
        index = index + 1
        continue

    if breed in cache:
        row['Dog_Breed_Normalized'] = cache[breed]
        index = index + 1
        continue

    # Exact match (fix casing if needed)
    if breed.lower() in akc_lookup:
        normalized = akc_lookup[breed.lower()]
    else:
        suggestions = sorted(akc_breeds, key=lambda b: levenshtein(breed, b))[:3]
        print(f"\n{index}. {breed!r}")
        for i, s in enumerate(suggestions, 1):
            print(f"  {i}. {s}")
        choice = input(f"Choose 1-3, type a breed, q to quit, or Enter for {FALLBACK_BREED!r}: ").strip()
        if choice in ('1', '2', '3'):
            normalized = suggestions[int(choice) - 1]
        elif choice == "q":
            break
        elif choice:
            closest = sorted(akc_breeds, key=lambda b: levenshtein(choice, b))[0]
            if closest.lower() != choice.lower():
                confirm = input(f"  Did you mean {closest!r}? (Y/n): ").strip().lower()
                closest = closest if confirm != 'n' else choice
            normalized = closest
        else:
            normalized = FALLBACK_BREED

    cache[breed] = normalized
    index = index + 1
    row['Dog_Breed_Normalized'] = normalized

with open('Unique_Dogs_of_Cambridge_20260406.csv', 'w', newline='') as f:
    writer = csv.DictWriter(f, fieldnames=fieldnames + ['Dog_Breed_Normalized'])
    writer.writeheader()
    writer.writerows(rows)

print(f"\nDone. Normalized {len(cache)} unique breeds.")
