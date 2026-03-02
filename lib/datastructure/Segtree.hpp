template <
  typename S,
  auto op,
  auto e
>
class Segtree {
  private:
  int N, sz;
  std::vector<S> dat;

  void pushup(int idx) { dat[idx] = op(dat[idx * 2], dat[idx * 2 + 1]); }

  public:
  Segtree() {}
  explicit Segtree(int n) : Segtree(std::vector<S>(n, e())) {}
  explicit Segtree(int n, const S &x) : Segtree(std::vector<S>(n, x)) {}
  explicit Segtree(const std::vector<S> &v) : N(v.size()) {
    sz = std::bit_ceil((unsigned int)N);
    dat.assign(sz * 2, e());

    for (int i = 0; i < N; ++i) dat[sz + i] = v[i];
    for (int i = sz - 1; i >= 1; --i) pushup(i);
  }

  void set(int idx, const S &x) {
    assert(0 <= idx && idx < N);
    idx += sz;
    dat[idx] = x;
    while (idx > 1) {
      idx >>= 1;
      pushup(idx);
    }
  }

  void add(int idx, const S &x) {
    assert(0 <= idx && idx < N);
    idx += sz;
    dat[idx] += x;
    while (idx > 1) {
      idx >>= 1;
      pushup(idx);
    }
  }

  S fold(int l, int r) const {
    assert(0 <= l && l <= r && r <= N);
    S resl = e(), resr = e();

    for (l += sz, r += sz; l < r; l >>= 1, r >>= 1) {
      if (l & 1) resl = op(resl, dat[l++]);
      if (r & 1) resr = op(dat[--r], resr);
    }

    return op(resl, resr);
  }

  S all_fold() const noexcept { return dat[1]; }

  S get(int idx) const {
    assert(0 <= idx && idx < N);
    return dat[idx + sz];
  }

  S operator[](int idx) const noexcept { return dat[idx + sz]; }

  template<typename F>
  int max_right(int l, const F &f) const {
    assert(0 <= l && l <= N);
    assert(f(e()));
    if (l == N) return N;
    l += sz;
    S prod = e();

    do {
      while (!(l & 1)) l >>= 1;
      if (!f(op(prod, dat[l]))) {
        while (l < sz) {
          l <<= 1;
          if (f(op(prod, dat[l]))) prod = op(prod, dat[l++]);
        }
        return l - sz;
      }
      prod = op(prod, dat[l++]);
    } while ((l & -l) != l);
    
    return N;
  }
  
  template <typename F>
  int min_left(int r, const F &f) const {
    assert(0 <= r && r <= N);
    assert(f(e()));
    if (r == 0) return 0;
    r += sz;
    S prod = e();

    do {
      --r;
      while (r > 1 && (r & 1)) r >>= 1;
      if (!f(op(dat[r], prod))) {
        while (r < sz) {
          r = r * 2 + 1;
          if (f(op(dat[r], prod))) prod = op(dat[r--], prod);
        }
        return r + 1 - sz;
      }
      prod = op(dat[r], prod);
    } while ((r & -r) != r);

    return 0;
  }
};
