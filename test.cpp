#include <iostream>
#include <vector>
#include <string>
#include <algorithm>
#include <stdexcept>
#include <cassert>

// Big Integer Class for handling arbitrarily large integers (base-10 internal)
class BigInteger {
public:
    std::vector<int> digits; // little-endian (least significant first), each 0..9
    bool negative;

    BigInteger() : negative(false) { digits = {0}; }

    BigInteger(long long num) : negative(false) {
        if (num < 0) { negative = true; num = -num; }
        if (num == 0) { digits = {0}; return; }
        digits.clear();
        while (num > 0) {
            digits.push_back(int(num % 10));
            num /= 10;
        }
    }

    // Construct from decimal string (optional leading '+','-')
    BigInteger(const std::string& str) : negative(false) {
        if (str.empty()) throw std::invalid_argument("Empty string");
        int start = 0;
        if (str[0] == '-') { negative = true; start = 1; }
        else if (str[0] == '+') { start = 1; }

        digits.clear();
        for (int i = (int)str.size() - 1; i >= start; --i) {
            char c = str[i];
            if (c < '0' || c > '9') throw std::invalid_argument("Non-decimal digit in string constructor");
            digits.push_back(c - '0');
        }
        trim();
    }

    void trim() {
        while (digits.size() > 1 && digits.back() == 0) digits.pop_back();
        if (digits.size() == 1 && digits[0] == 0) negative = false;
    }

    // absolute comparison
    static int cmpAbs(const BigInteger& a, const BigInteger& b) {
        if (a.digits.size() != b.digits.size()) return a.digits.size() < b.digits.size() ? -1 : 1;
        for (int i = (int)a.digits.size() - 1; i >= 0; --i) {
            if (a.digits[i] != b.digits[i]) return a.digits[i] < b.digits[i] ? -1 : 1;
        }
        return 0;
    }

    // add absolute values (assumes result positive)
    static BigInteger addAbs(const BigInteger& a, const BigInteger& b) {
        BigInteger res;
        res.digits.clear();
        int carry = 0;
        size_t n = std::max(a.digits.size(), b.digits.size());
        for (size_t i = 0; i < n || carry; ++i) {
            int av = i < a.digits.size() ? a.digits[i] : 0;
            int bv = i < b.digits.size() ? b.digits[i] : 0;
            int s = av + bv + carry;
            res.digits.push_back(s % 10);
            carry = s / 10;
        }
        res.trim();
        return res;
    }

    // assume a >= b in absolute value
    static BigInteger subAbs(const BigInteger& a, const BigInteger& b) {
        BigInteger res;
        res.digits.clear();
        int borrow = 0;
        for (size_t i = 0; i < a.digits.size(); ++i) {
            int av = a.digits[i];
            int bv = i < b.digits.size() ? b.digits[i] : 0;
            int d = av - bv - borrow;
            if (d < 0) { d += 10; borrow = 1; } else borrow = 0;
            res.digits.push_back(d);
        }
        res.trim();
        return res;
    }

    BigInteger operator+(const BigInteger& other) const {
        BigInteger res;
        if (negative == other.negative) {
            res = addAbs(*this, other);
            res.negative = negative;
        } else {
            int cmp = cmpAbs(*this, other);
            if (cmp == 0) {
                res = BigInteger(0);
            } else if (cmp > 0) { // |this| > |other|
                res = subAbs(*this, other);
                res.negative = negative;
            } else {
                res = subAbs(other, *this);
                res.negative = other.negative;
            }
        }
        res.trim();
        return res;
    }

    BigInteger operator-(const BigInteger& other) const {
        BigInteger negOther = other;
        negOther.negative = !other.negative;
        return *this + negOther;
    }

    // multiply by small int (0..9)
    BigInteger mulInt(int m) const {
        if (m == 0) return BigInteger(0);
        if (m == 1) return *this;
        BigInteger res;
        res.digits.assign(digits.size() + 5, 0);
        long long carry = 0;
        for (size_t i = 0; i < digits.size(); ++i) {
            long long prod = 1LL * digits[i] * m + carry;
            res.digits[i] = int(prod % 10);
            carry = prod / 10;
        }
        size_t idx = digits.size();
        while (carry) {
            res.digits[idx++] = int(carry % 10);
            carry /= 10;
        }
        res.trim();
        res.negative = negative;
        return res;
    }

    BigInteger operator*(const BigInteger& other) const {
        BigInteger res;
        res.negative = (negative != other.negative);
        res.digits.assign(digits.size() + other.digits.size(), 0);
        for (size_t i = 0; i < digits.size(); ++i) {
            long long carry = 0;
            for (size_t j = 0; j < other.digits.size() || carry; ++j) {
                long long cur = res.digits[i + j] + 1LL * digits[i] * (j < other.digits.size() ? other.digits[j] : 0) + carry;
                res.digits[i + j] = int(cur % 10);
                carry = cur / 10;
            }
        }
        res.trim();
        return res;
    }

    // divmod where quotient and remainder returned; divisor != 0
    static std::pair<BigInteger, BigInteger> divmod(const BigInteger& a, const BigInteger& b) {
        if (b.isZero()) throw std::runtime_error("Division by zero");
        BigInteger dividend = a.abs();
        BigInteger divisor = b.abs();

        if (cmpAbs(dividend, divisor) < 0) {
            return { BigInteger(0), dividend };
        }

        BigInteger quotient;
        quotient.digits.assign(dividend.digits.size(), 0);

        BigInteger current(0);
        // iterate from most significant digit to least
        for (int i = (int)dividend.digits.size() - 1; i >= 0; --i) {
            // current = current * 10 + dividend.digits[i]
            current = current.mulInt(10);
            // add the digit
            BigInteger addDigit(dividend.digits[i]);
            current = current + addDigit;

            // find qt digit: 0..9 via binary search
            int low = 0, high = 9, best = 0;
            while (low <= high) {
                int mid = (low + high) >> 1;
                BigInteger prod = divisor.mulInt(mid);
                if (cmpAbs(prod, current) <= 0) {
                    best = mid;
                    low = mid + 1;
                } else high = mid - 1;
            }
            quotient.digits[i] = best;
            if (best != 0) current = current - divisor.mulInt(best);
        }
        quotient.negative = (a.negative != b.negative);
        quotient.trim();
        current.negative = false;
        return { quotient, current };
    }

    BigInteger operator/(const BigInteger& other) const {
        return divmod(*this, other).first;
    }

    BigInteger operator%(const BigInteger& other) const {
        return divmod(*this, other).second;
    }

    bool operator<(const BigInteger& other) const {
        if (negative != other.negative) return negative;
        int cmp = cmpAbs(*this, other);
        if (!negative) return cmp < 0;
        else return cmp > 0;
    }

    bool operator==(const BigInteger& other) const {
        return negative == other.negative && digits == other.digits;
    }

    bool operator!=(const BigInteger& other) const { return !(*this == other); }

    bool isZero() const { return digits.size() == 1 && digits[0] == 0; }

    std::string toString() const {
        if (isZero()) return "0";
        std::string s;
        if (negative) s.push_back('-');
        for (int i = (int)digits.size() - 1; i >= 0; --i) s.push_back(char('0' + digits[i]));
        return s;
    }

    BigInteger abs() const {
        BigInteger r = *this; r.negative = false; return r;
    }

    // unary minus
    BigInteger operator-() const {
        BigInteger r = *this;
        if (!isZero()) r.negative = !r.negative;
        return r;
    }
};

// Rational Number Class
class Rational {
private:
    BigInteger numerator;
    BigInteger denominator;

    static BigInteger findGCD(BigInteger a, BigInteger b) {
        a = a.abs(); b = b.abs();
        while (!b.isZero()) {
            BigInteger r = a % b;
            a = b;
            b = r;
        }
        return a;
    }

    void reduce() {
        if (denominator.isZero()) throw std::runtime_error("Division by zero in Rational");
        if (numerator.isZero()) { denominator = BigInteger(1); return; }
        BigInteger g = findGCD(numerator.abs(), denominator.abs());
        numerator = numerator / g;
        denominator = denominator / g;
        if (denominator.negative) {
            numerator = -numerator;
            denominator = -denominator;
        }
    }

public:
    Rational() : numerator(0), denominator(1) {}
    Rational(const BigInteger& n) : numerator(n), denominator(1) {}
    Rational(const BigInteger& n, const BigInteger& d) : numerator(n), denominator(d) { reduce(); }

    Rational operator+(const Rational& other) const {
        BigInteger new_num = numerator * other.denominator + other.numerator * denominator;
        BigInteger new_den = denominator * other.denominator;
        return Rational(new_num, new_den);
    }

    Rational operator-(const Rational& other) const {
        BigInteger new_num = numerator * other.denominator - other.numerator * denominator;
        BigInteger new_den = denominator * other.denominator;
        return Rational(new_num, new_den);
    }

    Rational operator*(const Rational& other) const {
        BigInteger new_num = numerator * other.numerator;
        BigInteger new_den = denominator * other.denominator;
        return Rational(new_num, new_den);
    }

    Rational operator/(const Rational& other) const {
        if (other.numerator.isZero()) throw std::runtime_error("Division by zero Rational");
        BigInteger new_num = numerator * other.denominator;
        BigInteger new_den = denominator * other.numerator;
        return Rational(new_num, new_den);
    }

    bool operator<(const Rational& other) const {
        BigInteger left = numerator * other.denominator;
        BigInteger right = other.numerator * denominator;
        return left < right;
    }
    bool operator>(const Rational& other) const { return other < *this; }
    bool operator==(const Rational& other) const {
        return numerator * other.denominator == other.numerator * denominator;
    }
    bool operator!=(const Rational& other) const { return !(*this == other); }

    std::string toString() const {
        if (denominator == BigInteger(1)) return numerator.toString();
        return numerator.toString() + "/" + denominator.toString();
    }

    bool isZero() const { return numerator.isZero(); }

    Rational abs() const {
        return Rational(numerator.abs(), denominator.abs());
    }
};

// Convert string representation of number in base N to BigInteger
BigInteger convertBaseNToDecimal(const std::string& str, int base) {
    if (base < 2 || base > 36) {
        throw std::invalid_argument("Base must be between 2 and 36");
    }

    BigInteger result(0);
    BigInteger base_big(base);

    for (char c : str) {
        int digit_val;
        if (c >= '0' && c <= '9') digit_val = c - '0';
        else if (c >= 'A' && c <= 'Z') digit_val = c - 'A' + 10;
        else if (c >= 'a' && c <= 'z') digit_val = c - 'a' + 10;
        else throw std::invalid_argument("Invalid character in number string");

        if (digit_val >= base) throw std::invalid_argument("Digit value exceeds base");
        result = result * base_big + BigInteger(digit_val);
    }

    return result;
}

// Solve system of linear equations using Gaussian elimination (augmented_matrix n x (n+1))
void gaussianElimination(std::vector<std::vector<Rational>>& augmented_matrix, std::vector<Rational>& solution) {
    int n = (int)augmented_matrix.size();

    // Forward elimination
    for (int i = 0; i < n; ++i) {
        // Find pivot (largest absolute value in column i)
        int pivot_row = i;
        for (int j = i + 1; j < n; ++j) {
            if (augmented_matrix[j][i].abs() > augmented_matrix[pivot_row][i].abs()) pivot_row = j;
        }

        if (pivot_row != i) std::swap(augmented_matrix[i], augmented_matrix[pivot_row]);

        if (augmented_matrix[i][i].isZero()) throw std::runtime_error("Matrix is singular or nearly singular");

        // Normalize and eliminate
        for (int j = i + 1; j < n; ++j) {
            Rational factor = augmented_matrix[j][i] / augmented_matrix[i][i];
            for (int k = i; k <= n; ++k) {
                augmented_matrix[j][k] = augmented_matrix[j][k] - factor * augmented_matrix[i][k];
            }
        }
    }

    // Back substitution
    solution.assign(n, Rational(0));
    for (int i = n - 1; i >= 0; --i) {
        Rational sum(0);
        for (int j = i + 1; j < n; ++j) {
            sum = sum + augmented_matrix[i][j] * solution[j];
        }
        solution[i] = (augmented_matrix[i][n] - sum) / augmented_matrix[i][i];
    }
}

// Main function
// Main function
int main() {
    try {
        int n,k;
        std::cin >> n >>k; // number of points
 if (n < k) {
        std::cerr << "Error: Number of data points (n) must be >= k.\n";
        return 1;
    }
        std::vector<long long> x_values(n), bases(n);
        std::vector<std::string> y_strings(n);

        // Read x, base, y
        for (int i = 0; i < n; ++i) {
            long long x, base;
            std::string y_str;
            if (!(std::cin >> x >> base >> y_str)) {
                std::cerr << "Expected format: x base y\n";
                return 1;
            }
            x_values[i] = x;
            bases[i] = base;
            y_strings[i] = y_str;
        }

        // Convert y from its given base to decimal BigInteger
        std::vector<BigInteger> y_values(n);
        for (int i = 0; i < n; ++i) {
            y_values[i] = convertBaseNToDecimal(y_strings[i], bases[i]);
        }

        // Create design matrix A: n x 3 (x², x, 1) and vector b: n x 1
        std::vector<std::vector<Rational>> A(n, std::vector<Rational>(3));
        std::vector<Rational> b(n);
        for (int i = 0; i < n; ++i) {
            BigInteger xBI(x_values[i]);
            BigInteger x2 = xBI * xBI;

            A[i][0] = Rational(x2);                  // coefficient for a
            A[i][1] = Rational(xBI);                 // coefficient for b
            A[i][2] = Rational(BigInteger(1));       // coefficient for c
            b[i]     = Rational(y_values[i]);
        }

        // Compute Aᵀ * A and Aᵀ * b
        std::vector<std::vector<Rational>> ATA(3, std::vector<Rational>(3));
        std::vector<Rational> ATb(3);

        for (int r = 0; r < 3; ++r) {
            for (int c = 0; c < 3; ++c) {
                Rational sum(0);
                for (int k = 0; k < n; ++k) {
                    sum = sum + (A[k][r] * A[k][c]);
                }
                ATA[r][c] = sum;
            }
            Rational sumB(0);
            for (int k = 0; k < n; ++k) {
                sumB = sumB + (A[k][r] * b[k]);
            }
            ATb[r] = sumB;
        }

        // Merge ATA and ATb into augmented matrix for Gaussian elimination
        std::vector<std::vector<Rational>> augmented(3, std::vector<Rational>(4));
        for (int i = 0; i < 3; ++i) {
            for (int j = 0; j < 3; ++j) {
                augmented[i][j] = ATA[i][j];
            }
            augmented[i][3] = ATb[i];
        }

        // Solve the system
        std::vector<Rational> solution;
        gaussianElimination(augmented, solution);

        std::cout << "a = " << solution[0].toString() << "\n";
        std::cout << "b = " << solution[1].toString() << "\n";
        std::cout << "c = " << solution[2].toString() << "\n";

    } catch (const std::exception& e) {
        std::cerr << "Error: " << e.what() << "\n";
        return 1;
    }
    return 0;
}
