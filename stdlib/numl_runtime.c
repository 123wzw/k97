#include <stdio.h>
#include <stdlib.h>
#include <math.h>
#include <string.h>

double* numl_matrix_alloc(int rows, int cols) {
    double* mat = (double*)malloc(rows * cols * sizeof(double));
    if (!mat) {
        fprintf(stderr, "numl: matrix allocation failed\n");
        exit(1);
    }
    for (int i = 0; i < rows * cols; i++) {
        mat[i] = 0.0;
    }
    return mat;
}

void numl_matrix_free(double* mat) {
    if (mat) free(mat);
}

double numl_matrix_get(double* mat, int rows, int i, int j) {
    return mat[i * rows + j];
}

void numl_matrix_set(double* mat, int rows, int i, int j, double val) {
    mat[i * rows + j] = val;
}

double* numl_matrix_mul(double* a, int ra, int ca, double* b, int rb, int cb) {
    if (ca != rb) {
        fprintf(stderr, "numl: matrix multiplication dimension mismatch\n");
        return NULL;
    }
    double* c = numl_matrix_alloc(ra, cb);
    for (int i = 0; i < ra; i++) {
        for (int j = 0; j < cb; j++) {
            double sum = 0.0;
            for (int k = 0; k < ca; k++) {
                sum += numl_matrix_get(a, ca, i, k) * numl_matrix_get(b, cb, k, j);
            }
            numl_matrix_set(c, cb, i, j, sum);
        }
    }
    return c;
}

double* numl_matrix_add(double* a, int rows, int cols, double* b) {
    double* c = numl_matrix_alloc(rows, cols);
    for (int i = 0; i < rows; i++) {
        for (int j = 0; j < cols; j++) {
            numl_matrix_set(c, cols, i, j,
                numl_matrix_get(a, cols, i, j) + numl_matrix_get(b, cols, i, j));
        }
    }
    return c;
}

double* numl_matrix_sub(double* a, int rows, int cols, double* b) {
    double* c = numl_matrix_alloc(rows, cols);
    for (int i = 0; i < rows; i++) {
        for (int j = 0; j < cols; j++) {
            numl_matrix_set(c, cols, i, j,
                numl_matrix_get(a, cols, i, j) - numl_matrix_get(b, cols, i, j));
        }
    }
    return c;
}

double* numl_matrix_scale(double* a, int rows, int cols, double s) {
    double* c = numl_matrix_alloc(rows, cols);
    for (int i = 0; i < rows; i++) {
        for (int j = 0; j < cols; j++) {
            numl_matrix_set(c, cols, i, j, numl_matrix_get(a, cols, i, j) * s);
        }
    }
    return c;
}

double* numl_matrix_transpose(double* a, int rows, int cols) {
    double* t = numl_matrix_alloc(cols, rows);
    for (int i = 0; i < rows; i++) {
        for (int j = 0; j < cols; j++) {
            numl_matrix_set(t, rows, j, i, numl_matrix_get(a, cols, i, j));
        }
    }
    return t;
}

double numl_matrix_det(double* a, int n) {
    double* m = (double*)malloc(n * n * sizeof(double));
    memcpy(m, a, n * n * sizeof(double));
    double det = 1.0;
    for (int i = 0; i < n; i++) {
        int max_row = i;
        for (int k = i + 1; k < n; k++) {
            if (fabs(m[k * n + i]) > fabs(m[max_row * n + i])) {
                max_row = k;
            }
        }
        if (max_row != i) {
            for (int j = 0; j < n; j++) {
                double tmp = m[i * n + j];
                m[i * n + j] = m[max_row * n + j];
                m[max_row * n + j] = tmp;
            }
            det = -det;
        }
        if (fabs(m[i * n + i]) < 1e-12) {
            free(m);
            return 0.0;
        }
        det *= m[i * n + i];
        for (int k = i + 1; k < n; k++) {
            double factor = m[k * n + i] / m[i * n + i];
            for (int j = i; j < n; j++) {
                m[k * n + j] -= factor * m[i * n + j];
            }
        }
    }
    free(m);
    return det;
}

double* numl_matrix_inverse(double* a, int n) {
    double* aug = (double*)malloc(n * 2 * n * sizeof(double));
    for (int i = 0; i < n; i++) {
        for (int j = 0; j < n; j++) {
            aug[i * 2 * n + j] = a[i * n + j];
        }
        for (int j = n; j < 2 * n; j++) {
            aug[i * 2 * n + j] = (j - n == i) ? 1.0 : 0.0;
        }
    }
    for (int i = 0; i < n; i++) {
        int max_row = i;
        for (int k = i + 1; k < n; k++) {
            if (fabs(aug[k * 2 * n + i]) > fabs(aug[max_row * 2 * n + i])) {
                max_row = k;
            }
        }
        if (max_row != i) {
            for (int j = 0; j < 2 * n; j++) {
                double tmp = aug[i * 2 * n + j];
                aug[i * 2 * n + j] = aug[max_row * 2 * n + j];
                aug[max_row * 2 * n + j] = tmp;
            }
        }
        double pivot = aug[i * 2 * n + i];
        if (fabs(pivot) < 1e-12) {
            fprintf(stderr, "numl: singular matrix, cannot invert\n");
            free(aug);
            return NULL;
        }
        for (int j = 0; j < 2 * n; j++) {
            aug[i * 2 * n + j] /= pivot;
        }
        for (int k = 0; k < n; k++) {
            if (k != i) {
                double factor = aug[k * 2 * n + i];
                for (int j = 0; j < 2 * n; j++) {
                    aug[k * 2 * n + j] -= factor * aug[i * 2 * n + j];
                }
            }
        }
    }
    double* inv = numl_matrix_alloc(n, n);
    for (int i = 0; i < n; i++) {
        for (int j = 0; j < n; j++) {
            inv[i * n + j] = aug[i * 2 * n + n + j];
        }
    }
    free(aug);
    return inv;
}

double* numl_matrix_solve(double* A, int n, double* b) {
    double* aug = (double*)malloc(n * (n + 1) * sizeof(double));
    for (int i = 0; i < n; i++) {
        for (int j = 0; j < n; j++) {
            aug[i * (n + 1) + j] = A[i * n + j];
        }
        aug[i * (n + 1) + n] = b[i];
    }
    for (int col = 0; col < n; col++) {
        int max_row = col;
        for (int row = col + 1; row < n; row++) {
            if (fabs(aug[row * (n + 1) + col]) > fabs(aug[max_row * (n + 1) + col])) {
                max_row = row;
            }
        }
        if (max_row != col) {
            for (int j = 0; j <= n; j++) {
                double tmp = aug[col * (n + 1) + j];
                aug[col * (n + 1) + j] = aug[max_row * (n + 1) + j];
                aug[max_row * (n + 1) + j] = tmp;
            }
        }
        double pivot = aug[col * (n + 1) + col];
        if (fabs(pivot) < 1e-12) {
            fprintf(stderr, "numl: singular system, cannot solve\n");
            free(aug);
            return NULL;
        }
        for (int j = col; j <= n; j++) {
            aug[col * (n + 1) + j] /= pivot;
        }
        for (int row = 0; row < n; row++) {
            if (row != col) {
                double factor = aug[row * (n + 1) + col];
                for (int j = col; j <= n; j++) {
                    aug[row * (n + 1) + j] -= factor * aug[col * (n + 1) + j];
                }
            }
        }
    }
    double* x = numl_matrix_alloc(n, 1);
    for (int i = 0; i < n; i++) {
        x[i] = aug[i * (n + 1) + n];
    }
    free(aug);
    return x;
}

double* numl_lu_decompose(double* A, int n) {
    double* L = (double*)calloc(n * n, sizeof(double));
    double* U = (double*)calloc(n * n, sizeof(double));
    if (!L || !U) { free(L); free(U); return NULL; }
    for (int i = 0; i < n; i++) {
        L[i * n + i] = 1.0;
        for (int j = 0; j < n; j++) {
            double sum = 0.0;
            if (i <= j) {
                for (int k = 0; k < i; k++) {
                    sum += L[i * n + k] * U[k * n + j];
                }
                U[i * n + j] = A[i * n + j] - sum;
            } else {
                for (int k = 0; k < j; k++) {
                    sum += L[i * n + k] * U[k * n + j];
                }
                if (fabs(U[j * n + j]) < 1e-12) { free(L); free(U); return NULL; }
                L[i * n + j] = (A[i * n + j] - sum) / U[j * n + j];
            }
        }
    }
    double* result = (double*)malloc(2 * n * n * sizeof(double));
    memcpy(result, L, n * n * sizeof(double));
    memcpy(result + n * n, U, n * n * sizeof(double));
    free(L); free(U);
    return result;
}

double numl_vector_dot(double* a, double* b, int n) {
    double sum = 0.0;
    for (int i = 0; i < n; i++) {
        sum += a[i] * b[i];
    }
    return sum;
}

double numl_vector_norm(double* a, int n) {
    return sqrt(numl_vector_dot(a, a, n));
}

void numl_matrix_print(double* mat, int rows, int cols) {
    for (int i = 0; i < rows; i++) {
        for (int j = 0; j < cols; j++) {
            printf("%.6f ", mat[i * cols + j]);
        }
        printf("\n");
    }
}
