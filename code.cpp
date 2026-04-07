#include <iostream>
#include <string>
#include <vector>
#include <cctype>
#include <algorithm>

using namespace std;

struct Term {
    long long a, b, c, d;
    bool operator<(const Term& o) const {
        if (b != o.b) return b > o.b;
        if (c != o.c) return c > o.c;
        return d > o.d;
    }
    bool operator==(const Term& o) const {
        return b == o.b && c == o.c && d == o.d;
    }
};

struct Poly {
    vector<Term> terms;
    Poly() {}
    Poly(long long a) {
        if (a != 0) terms.push_back({a, 0, 0, 0});
    }
    Poly(Term t) {
        if (t.a != 0) terms.push_back(t);
    }
    void simplify() {
        if (terms.empty()) return;
        sort(terms.begin(), terms.end());
        vector<Term> res;
        Term curr = terms[0];
        for (size_t i = 1; i < terms.size(); i++) {
            if (terms[i] == curr) {
                curr.a += terms[i].a;
            } else {
                if (curr.a != 0) res.push_back(curr);
                curr = terms[i];
            }
        }
        if (curr.a != 0) res.push_back(curr);
        terms = res;
    }
    Poly operator+(const Poly& o) const {
        Poly res;
        res.terms = terms;
        res.terms.insert(res.terms.end(), o.terms.begin(), o.terms.end());
        res.simplify();
        return res;
    }
    Poly operator-(const Poly& o) const {
        Poly res;
        res.terms = terms;
        for (auto t : o.terms) {
            t.a = -t.a;
            res.terms.push_back(t);
        }
        res.simplify();
        return res;
    }
    Poly operator*(const Poly& o) const {
        Poly res;
        for (auto t1 : terms) {
            for (auto t2 : o.terms) {
                res.terms.push_back({t1.a * t2.a, t1.b + t2.b, t1.c + t2.c, t1.d + t2.d});
            }
        }
        res.simplify();
        return res;
    }
    Poly derivate() const {
        Poly res;
        for (auto t : terms) {
            if (t.b >= 1) {
                res.terms.push_back({t.a * t.b, t.b - 1, t.c, t.d});
            }
            if (t.c >= 1) {
                res.terms.push_back({t.a * t.c, t.b, t.c - 1, t.d + 1});
            }
            if (t.d >= 1) {
                res.terms.push_back({-t.a * t.d, t.b, t.c + 1, t.d - 1});
            }
        }
        res.simplify();
        return res;
    }
};

struct Frac {
    Poly p, q;
    Frac() : p(0), q(1) {}
    Frac(Poly _p, Poly _q) : p(_p), q(_q) {}
    Frac(Poly _p) : p(_p), q(1) {}
    Frac operator+(const Frac& o) const {
        return Frac(p * o.q + o.p * q, q * o.q);
    }
    Frac operator-(const Frac& o) const {
        return Frac(p * o.q - o.p * q, q * o.q);
    }
    Frac operator*(const Frac& o) const {
        return Frac(p * o.p, q * o.q);
    }
    Frac operator/(const Frac& o) const {
        return Frac(p * o.q, q * o.p);
    }
    Frac derivate() const {
        return Frac(p.derivate() * q - q.derivate() * p, q * q);
    }
};

string format_poly(const Poly& poly) {
    if (poly.terms.empty()) return "0";
    string res = "";
    for (size_t i = 0; i < poly.terms.size(); i++) {
        Term t = poly.terms[i];
        if (i > 0 && t.a > 0) res += "+";
        if (t.a < 0) {
            res += "-";
        }
        long long abs_a = abs(t.a);
        bool is_const = (t.b == 0 && t.c == 0 && t.d == 0);
        if (abs_a != 1 || is_const) {
            res += to_string(abs_a);
        }
        if (t.b > 0) {
            res += "x";
            if (t.b > 1) res += "^" + to_string(t.b);
        }
        if (t.c > 0) {
            res += "sin";
            if (t.c > 1) res += "^" + to_string(t.c);
            res += "x";
        }
        if (t.d > 0) {
            res += "cos";
            if (t.d > 1) res += "^" + to_string(t.d);
            res += "x";
        }
    }
    return res;
}

string format_frac(const Frac& f) {
    string s1 = format_poly(f.p);
    string s2 = format_poly(f.q);
    if (s1 == "0") return "0";
    if (s2 == "1") return s1;
    
    string res = "";
    if (f.p.terms.size() > 1) res += "(" + s1 + ")";
    else res += s1;
    
    res += "/";
    
    if (f.q.terms.size() > 1) res += "(" + s2 + ")";
    else res += s2;
    
    return res;
}

Term parse_term(const string& s) {
    Term t = {1, 0, 0, 0};
    size_t i = 0;
    if (isdigit(s[i])) {
        long long a = 0;
        while (i < s.length() && isdigit(s[i])) {
            a = a * 10 + (s[i] - '0');
            i++;
        }
        t.a = a;
    }
    while (i < s.length()) {
        if (s[i] == 'x') {
            i++;
            if (i < s.length() && s[i] == '^') {
                i++;
                long long b = 0;
                while (i < s.length() && isdigit(s[i])) {
                    b = b * 10 + (s[i] - '0');
                    i++;
                }
                t.b = b;
            } else {
                t.b = 1;
            }
        } else if (i + 2 < s.length() && s.substr(i, 3) == "sin") {
            i += 3;
            if (i < s.length() && s[i] == '^') {
                i++;
                long long c = 0;
                while (i < s.length() && isdigit(s[i])) {
                    c = c * 10 + (s[i] - '0');
                    i++;
                }
                t.c = c;
            } else {
                t.c = 1;
            }
            if (i < s.length() && s[i] == 'x') {
                i++;
            }
        } else if (i + 2 < s.length() && s.substr(i, 3) == "cos") {
            i += 3;
            if (i < s.length() && s[i] == '^') {
                i++;
                long long d = 0;
                while (i < s.length() && isdigit(s[i])) {
                    d = d * 10 + (s[i] - '0');
                    i++;
                }
                t.d = d;
            } else {
                t.d = 1;
            }
            if (i < s.length() && s[i] == 'x') {
                i++;
            }
        } else {
            i++;
        }
    }
    return t;
}

int pos_idx = 0;
vector<string> tokens;

Frac parse_E();
Frac parse_T();
Frac parse_F();

Frac parse_E() {
    Frac res = parse_T();
    while (pos_idx < tokens.size() && (tokens[pos_idx] == "+" || tokens[pos_idx] == "-")) {
        string op = tokens[pos_idx++];
        Frac next = parse_T();
        if (op == "+") res = res + next;
        else res = res - next;
    }
    return res;
}

Frac parse_T() {
    Frac res = parse_F();
    while (pos_idx < tokens.size() && (tokens[pos_idx] == "*" || tokens[pos_idx] == "/")) {
        string op = tokens[pos_idx++];
        Frac next = parse_F();
        if (op == "*") res = res * next;
        else res = res / next;
    }
    return res;
}

Frac parse_F() {
    if (pos_idx < tokens.size() && tokens[pos_idx] == "(") {
        pos_idx++;
        Frac res = parse_E();
        pos_idx++; // skip ")"
        return res;
    } else if (pos_idx < tokens.size() && tokens[pos_idx] == "+") {
        pos_idx++;
        return parse_F();
    } else if (pos_idx < tokens.size() && tokens[pos_idx] == "-") {
        pos_idx++;
        Frac res = parse_F();
        Poly neg_p = res.p;
        for (auto& t : neg_p.terms) t.a = -t.a;
        return Frac(neg_p, res.q);
    } else {
        Term t = parse_term(tokens[pos_idx++]);
        return Frac(Poly(t));
    }
}

int main() {
    ios_base::sync_with_stdio(false);
    cin.tie(NULL);
    string s;
    if (cin >> s) {
        tokens.clear();
        pos_idx = 0;
        for (size_t i = 0; i < s.length(); ) {
            if (s[i] == '+' || s[i] == '-' || s[i] == '*' || s[i] == '/' || s[i] == '(' || s[i] == ')') {
                tokens.push_back(string(1, s[i]));
                i++;
            } else {
                size_t j = i;
                while (j < s.length() && (isalnum(s[j]) || s[j] == '^')) {
                    j++;
                }
                tokens.push_back(s.substr(i, j - i));
                i = j;
            }
        }
        Frac f = parse_E();
        cout << format_frac(f) << "\n";
        cout << format_frac(f.derivate()) << "\n";
    }
    return 0;
}
