import kendall_w
import os
import random
import re
import requests
import sys

from bs4 import BeautifulSoup
from collections import namedtuple

EventAnalysis = namedtuple('EventAnalysis', ['rater_count', 'item_count', 'kendall_coeff', 'random_coeff'])

is_test = len(sys.argv) > 1 and sys.argv[1] == '--test'
is_all = len(sys.argv) > 1 and sys.argv[1] == '--all'

def get_soup(url):
    req = requests.get(url)
    return BeautifulSoup(req.text, features="html.parser")


base_url = "https://eepro.com/results/2026/"
soup = get_soup(base_url)
links = soup.find_all("a")
links = [a for a in links if 'Final' in a.text]
all_results = {}
for link in links:
    event_key = link.attrs['href']
    event_key = re.sub(r'^\W+', '', event_key)
    event_key = re.sub(r'\.html$', '', event_key)

    if not is_all:
        if 'madjam' not in event_key:
            continue

    if is_test:
        if "asc" not in event_key or "jjfinals" not in event_key:
            continue

    print("Processing " + event_key)
    soup = get_soup(os.path.join(base_url, link.attrs['href']))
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
                continue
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


def event_analysis(event):
    analysis = {}

    for name, results in event.items():
        item_count = len(results)
        rater_count = len(results[0])

        w = kendall_w.compute_w(results)

        samples = [random_w(rater_count, item_count) for i in range(100)]
        mean = sum(samples) / len(samples)

        name = re.sub(r' +', ' ', name)   # Annoyingly, some division names have double spaces, which will break in test mode
        analysis[name] = EventAnalysis(rater_count=rater_count, item_count=item_count, kendall_coeff=w, random_coeff=mean)

    return analysis


def print_event_analysis(analysis, name):
    print(f"\nEVENT: {name}")
    print(f"| Division | Raters | Competitors | Kendall's | Random |")
    print(f"| -------- | ------ | ----------- | --------- | ------ |")
    for name, stats in analysis.items():
        print(f"| {name} | {stats.rater_count} | {stats.item_count} | {stats.kendall_coeff} | {stats.random_coeff} |")



if is_test:
    test_file = "dance/atlanta_2026.tsv"
    test_event = parse_file(test_file)
    expected_analysis = event_analysis(test_event)
    print_event_analysis(expected_analysis, "Atlanta 2026")
    for event_key, results in all_results.items():  # should only have one item
        actual_analysis = event_analysis(results)
        for key, actual in actual_analysis.items():
            expected = expected_analysis[key]
            assert expected.kendall_coeff == actual.kendall_coeff, f"Test mismatch in {key}: expected {expected.kendall_coeff} != actual {actual.kendall_coeff}"
else:
    for event_key, event_results in all_results.items():
        print_event_analysis(event_results, event_key)
