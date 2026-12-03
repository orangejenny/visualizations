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
for link in links:
    soup = get_soup(os.path.join(base_url, link.attrs['href']))
    tables = soup.find_all("table")
    pass


filenames = [
    "liberty_2026.tsv",
]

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


for filename in filenames:
    event = parse_file(filename)
    print(filename)
    for name, results in event.items():
        item_count = len(results)
        rater_count = len(results[0])
        print(f"\n{name}, {rater_count} raters, {item_count} items")

        w = kendall_w.compute_w(results)
        print(f"Results: {w}")

        samples = [random_w(rater_count, item_count) for i in range(100)]
        mean = sum(samples) / len(samples)
        print(f"Random:  {mean}")
