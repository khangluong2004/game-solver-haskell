import subprocess
import re
from time import time
import json

all_pitch = [f"{note}{octav}" for note in list('ABCDEFG') for octav in range(1, 4)]
print(all_pitch)
all_targets = []

for i in range(len(all_pitch)):
    for j in range(i+1, len(all_pitch)):
        for k in range(j+1, len(all_pitch)):
            all_targets.append((all_pitch[i], all_pitch[j], all_pitch[k]))

# print(all_targets)
# print("\n".join([("guessTest $ toChord \"" + " ".join(target) + "\"") for target in all_targets]))
# exit(0)

time_taken = []
all_num_guesses = []
for target in all_targets:
    start = time()
    result = subprocess.run('Main.exe',
                            input=f"{target[0]} {target[1]} {target[2]}\n",
                            capture_output=True,
                            text=True,
                            shell=True)
    end = time()
    output = result.stdout
    # print(output)
    num_guesses = int(re.match(r"^.*You got it in ([0-9]+).*$", output, re.DOTALL).group(1))
    # print(num_guesses)
    answer = re.match(r"^.*Your guess #\d+:  \[([A-G1-3, ]*)\]", output, re.DOTALL).group(1)
    # print(answer)
    answer_set = set(answer.split(','))
    target_set = set(target)

    all_num_guesses.append(num_guesses)
    time_taken.append(end - start)

    # print(target_set, answer_set)
    if answer_set != target_set:
        print("Wrong answer: ", target, answer)
        break

with open("result.json", "w") as fp:
    json.dump({
        "targets": all_targets,
        "time_taken": time_taken,
        "all_num_guesses": all_num_guesses
    }, fp)