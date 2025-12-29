import json
import numpy as np
import matplotlib.pyplot as plt
import random

result = {}
with open("result.json", "r") as fp:
    result = json.load(fp)

guess_arr = np.array(result["all_num_guesses"])
print(guess_arr)
print("Avg guess:", np.mean(result["all_num_guesses"]))
print("Avg score per test case (out of 1.25): ", np.mean(1.25 * 5/(guess_arr)))
print("Avg time per test case (in s): ", np.mean(result["time_taken"]))

plt.figure()
plt.hist(result["all_num_guesses"], bins=20)
plt.title("Number of guesses distribution")
plt.savefig("Number of guesses distribution")

plt.figure()
plt.hist(result["time_taken"])
plt.title("Time taken (in s) distribution")
plt.savefig("Time taken (in s) distribution")

plt.figure()
plt.hist(1.25 * 5/(guess_arr))
plt.title("Score per test case distribution")
plt.savefig("Score per test case distribution")

SAMPLE_SIZE = 40
SAMPLES = 100000

sample_scores = []
for _ in range(SAMPLES):
    total_score = sum(random.sample(list(1.25 * 5/(guess_arr)), k=SAMPLE_SIZE))
    sample_scores.append(total_score)

sample_scores = np.array(sample_scores)
print("Minimum sample score: ", min(sample_scores))
print("Average sample score: ", np.mean(sample_scores))
print("Probability less than 50: ", sum(sample_scores < 50) / len(sample_scores))

plt.figure()
plt.hist(sample_scores)
plt.title("Total score distribution")
plt.savefig("sample_score distribution")

worst_guess_num = max(result["all_num_guesses"])
worst_guess_target = result["targets"][result["all_num_guesses"].index(worst_guess_num)]
print("Target with worst guess num: ", 
      worst_guess_num, worst_guess_target)

worst_time = max(result["time_taken"])
worst_time_target = result["targets"][result["time_taken"].index(worst_time)]
print("Target with worst time: ", 
      worst_time, worst_time_target)