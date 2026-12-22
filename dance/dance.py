import kendall_w
import os
import random
import re
import requests

from bs4 import BeautifulSoup


def get_soup(url):
    req = requests.get(url)
    return BeautifulSoup(req.text, features="html.parser")


base_url = "https://eepro.com/results/2026/"
soup = get_soup(base_url)
links = soup.find_all("a")
links = [a for a in links if 'Final' in a.text]
all_results = {}
for link in links:
    soup = get_soup(os.path.join(base_url, link.attrs['href']))
    event_key = link.attrs['href']
    event_key = re.sub(r'^\W+', '', event_key)
    event_key = re.sub(r'\.html$', '', event_key)
    print("Processing " + event_key)
    tables = soup.find_all("table")
    event_results = {}
    for table in tables:
        rows = table.find_all("tr")
        if not len(rows):
            continue
        table_key = rows[0].text
        table_results = []
        for row in rows[2:]:     # First row is division label and second is headers
            cells = row.find_all("td")
            scores = cells[-1].text.split("-")
            try:
                scores = [int(s) for s in scores]
            except ValueError:
                continue
            try:
                assert " and " in cells[1].text, "This doesn't look like competitor names: " + cells[1].text      # Competitor names
                assert len(scores) == len(cells) - 4    # -4 because of cells for rank, names, bibs, and all scores
            except AssertionError:
                import pdb; pdb.set_trace()
                pass
            table_results.append(scores)
        if table_results:
            event_results[table_key] = table_results
    if event_results:
        all_results[event_key] = event_results


# Returns dict where keys are titles and values are matrices of scores
def parse_file(filename):
    with open(filename, 'r') as fin:
        lines = fin.readlines()

    all_results = {}

    div_key = ""
    div_results = []
    for line in lines:
        if line.startswith("Division"):
            if div_key:
                all_results[div_key] = div_results
            div_key = line.strip()
            div_results = []
        else:
            if re.search(r' \d+ +\d+ +', line):
                cells = line.split(" ")
                cells = cells[1:]   # cut off initial rank
                cells = [int(c) for c in cells if re.match(r'^\d+$', c)]
                div_results.append(cells)
    all_results[div_key] = div_results

    return all_results

# Returns coefficient for a randomly generated matrix with the given dimensions
def random_w(rater_count, item_count):
    random_temp = []
    for i in range(rater_count):
        ranks = list(range(1, item_count + 1))
        random.shuffle(ranks)
        random_temp.append(ranks)

    random_results = []
    for i in range(item_count):
        temp = [l[i] for l in random_temp]
        random_results.append(temp)

    return kendall_w.compute_w(random_results)


def print_event_results(event, name):
    print(f"\nEVENT: {name}")
    for name, results in event.items():
        item_count = len(results)
        rater_count = len(results[0])
        print(f"\n{name}, {rater_count} raters, {item_count} items")

        w = kendall_w.compute_w(results)
        print(f"Results: {w}")

        samples = [random_w(rater_count, item_count) for i in range(100)]
        mean = sum(samples) / len(samples)
        print(f"Random:  {mean}")


test_file = "dance/atlanta_2026.tsv"
test_event = parse_file(test_file)
print_event_results(test_event, "Atlanta 2026")

for event_key, event_results in all_results.items():
    if "asc" in event_key and "jjfinals" in event_key:
        print_event_results(event_results, event_key)
