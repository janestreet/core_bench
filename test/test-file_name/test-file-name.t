Exhibit the behavior on [-save]

  $ cd $TEST_DIR
  $ ./core_bench_test_file_name.exe -q 1 -save > /dev/null
  $ ls *.txt | sed -E 's/[-0-9]+/XXX/g'
  file_nameXXXs.txt

The quota truncates the last sample. The recorded runs are 0, 3, 6, 1.
The maximum should be the same before and after reloading the samples.

  $ sample_counts() {
  >   ./core_bench_test_file_name.exe -clear-columns "$@" samples | grep -Eo '[0-9]+ @ [0-9]+'
  > }
  $ sample_counts -quota 10x -linear 3 -save
  6 @ 4
  $ sample_counts -load file_name-*-10x.txt
  6 @ 4
