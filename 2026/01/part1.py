def run():
  freq = {}
  with open('input.txt') as f:
    for line in f:
      line = line.strip()
      if line == '':
        continue
      n = int(line)
      freq[n] = freq.get(n, 0) + 1

  most_freq = sorted(freq.items(), key=lambda item: -item[1])[:3]
  res = 1
  for n in most_freq:
    res *= n[0]
  print('most frequent: {}, product: {}'.format(most_freq, res))


if __name__ == '__main__':
  run()