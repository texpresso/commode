// Variable length arrays.

void vla(int n, int m) {
  int a[n];
  int b[n][m];
  int (*p)[m] = b;
  unsigned long s1 = sizeof a;
  unsigned long s2 = sizeof b[0];
  unsigned long s3 = sizeof(int[4][m]);
  a[0] = b[1][2] + p[0][1];
}

int matrix_sum(int rows, int cols, int m[rows][cols]) {
  int total = 0;
  for (int i = 0; i < rows; i++)
    for (int j = 0; j < cols; j++)
      total += m[i][j];
  return total;
}
