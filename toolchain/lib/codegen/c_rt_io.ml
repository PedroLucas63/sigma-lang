let c_runtime_io =
  {|__attribute__((unused)) static const char* sgm_trim_ws(const char *s) {
  size_t len = strlen(s);
  size_t start = 0;
  while (start < len && (s[start] == ' ' || s[start] == '\t')) start++;
  size_t end = len;
  while (end > start && (s[end - 1] == ' ' || s[end - 1] == '\t')) end--;
  char *out = (char*)malloc(end - start + 1);
  memcpy(out, s + start, end - start);
  out[end - start] = '\0';
  return out;
}

__attribute__((unused)) static const char* sgm_read_line(void) {
  fflush(stdout);
  size_t cap = 64;
  size_t len = 0;
  char *buf = (char*)malloc(cap);
  int c;
  bool got_any = false;
  while ((c = fgetc(stdin)) != EOF) {
    got_any = true;
    if (c == '\n') break;
    if (len + 1 >= cap) {
      cap *= 2;
      buf = (char*)realloc(buf, cap);
    }
    buf[len++] = (char)c;
  }
  if (!got_any && c == EOF) {
    free(buf);
    fprintf(stderr, "Runtime error: unexpected end of input (EOF) while reading from stdin\n");
    exit(1);
  }
  if (len > 0 && buf[len - 1] == '\r') len--;
  buf[len] = '\0';
  return buf;
}

__attribute__((unused)) static sgm_val_t sgm_parse_prim(sgm_tag_t tag, const char *raw) {
  switch (tag) {
    case SGM_TAG_I64: {
      const char *s = sgm_trim_ws(raw);
      size_t slen = strlen(s);
      size_t start = (slen > 0 && (s[0] == '+' || s[0] == '-')) ? 1 : 0;
      bool valid = (slen > start);
      for (size_t i = start; i < slen; i++) {
        if (s[i] < '0' || s[i] > '9') { valid = false; break; }
      }
      if (!valid) {
        fprintf(stderr, "Runtime error: failed to parse \"%s\" as 'int'\n", raw);
        exit(1);
      }
      bool neg = (s[0] == '-');
      uint64_t acc = 0;
      uint64_t limit = neg ? 9223372036854775808ULL : 9223372036854775807ULL;
      for (size_t i = start; i < slen; i++) {
        uint64_t d = (uint64_t)(s[i] - '0');
        if (acc > (limit - d) / 10ULL) {
          fprintf(stderr, "Runtime error: failed to parse \"%s\" as 'int'\n", raw);
          exit(1);
        }
        acc = acc * 10ULL + d;
      }
      int64_t res = neg
        ? ((acc == 9223372036854775808ULL) ? (-9223372036854775807LL - 1LL) : -(int64_t)acc)
        : (int64_t)acc;
      return sgm_val_i64(res);
    }
    case SGM_TAG_F32: {
      const char *s = sgm_trim_ws(raw);
      if (s[0] == '\0') {
        fprintf(stderr, "Runtime error: failed to parse \"%s\" as 'float'\n", raw);
        exit(1);
      }
      char *endp = NULL;
      float v = strtof(s, &endp);
      if (!endp || *endp != '\0' || isnan(v) || isinf(v)) {
        fprintf(stderr, "Runtime error: failed to parse \"%s\" as 'float'\n", raw);
        exit(1);
      }
      return sgm_val_f32(v);
    }
    case SGM_TAG_F64: {
      const char *s = sgm_trim_ws(raw);
      if (s[0] == '\0') {
        fprintf(stderr, "Runtime error: failed to parse \"%s\" as 'double'\n", raw);
        exit(1);
      }
      char *endp = NULL;
      double v = strtod(s, &endp);
      if (!endp || *endp != '\0' || isnan(v) || isinf(v)) {
        fprintf(stderr, "Runtime error: failed to parse \"%s\" as 'double'\n", raw);
        exit(1);
      }
      return sgm_val_f64(v);
    }
    case SGM_TAG_DEC: {
      const char *s = sgm_trim_ws(raw);
      size_t slen = strlen(s);
      size_t idx = 0;
      int neg = 0;
      if (idx < slen && (s[idx] == '+' || s[idx] == '-')) {
        if (s[idx] == '-') neg = 1;
        idx++;
      }
      bool seen_dot = false;
      bool seen_digit = false;
      int scale = 0;
      sgm_u128 coeff = 0;
      for (; idx < slen; idx++) {
        char c = s[idx];
        if (c == '.') {
          if (seen_dot) { seen_digit = false; break; }
          seen_dot = true;
        } else if (c >= '0' && c <= '9') {
          seen_digit = true;
          coeff = coeff * 10 + (sgm_u128)(c - '0');
          if (seen_dot) scale++;
        } else {
          seen_digit = false;
          break;
        }
      }
      if (!seen_digit) {
        fprintf(stderr, "Runtime error: failed to parse \"%s\" as 'decimal'\n", raw);
        exit(1);
      }
      return sgm_val_dec(sgm_dec_normalize(neg, scale, coeff));
    }
    case SGM_TAG_BOOL: {
      const char *s = sgm_trim_ws(raw);
      if (strcmp(s, "true") == 0) return sgm_val_bool(true);
      if (strcmp(s, "false") == 0) return sgm_val_bool(false);
      fprintf(stderr, "Runtime error: failed to parse \"%s\" as 'bool' (expected 'true' or 'false')\n", raw);
      exit(1);
    }
    case SGM_TAG_CHAR: {
      if (sgm_utf8_cp_len(raw) == 1) {
        char *dup = (char*)malloc(strlen(raw) + 1);
        strcpy(dup, raw);
        return sgm_val_char(dup);
      }
      const char *trimmed = sgm_trim_ws(raw);
      if (sgm_utf8_cp_len(trimmed) == 1) {
        return sgm_val_char(trimmed);
      }
      fprintf(stderr, "Runtime error: failed to parse \"%s\" as 'char' (expected a single character)\n", raw);
      exit(1);
    }
    case SGM_TAG_STR: {
      char *dup = (char*)malloc(strlen(raw) + 1);
      strcpy(dup, raw);
      return sgm_val_str(dup);
    }
    default:
      fprintf(stderr, "Runtime error: unsupported composite input type\n");
      exit(1);
  }
}

__attribute__((unused)) static void sgm_input_pack(const char *prompt, const char *mask, int n, const sgm_tag_t *tags, sgm_val_t *out_vals) {
  if (prompt) { fputs(prompt, stdout); fflush(stdout); }
  const char *line = sgm_read_line();
  if (!mask) {
    if (n == 1 && tags[0] == SGM_TAG_STR) { out_vals[0] = sgm_val_str(line); return; }
    size_t len = strlen(line), i = 0;
    int count = 0;
    const char **toks = (const char**)malloc((size_t)(n + 2) * sizeof(const char*));
    while (i < len) {
      while (i < len && (line[i] == ' ' || line[i] == '\t')) i++;
      if (i >= len) break;
      size_t start = i;
      while (i < len && line[i] != ' ' && line[i] != '\t') i++;
      if (count < n + 1) {
        char *tok = (char*)malloc(i - start + 1);
        memcpy(tok, line + start, i - start); tok[i - start] = '\0';
        toks[count] = tok;
      }
      count++;
    }
    if (count != n) {
      fprintf(stderr, "Runtime error: input expected %d whitespace-separated values, found %d in \"%s\"\n", n, count, line);
      exit(1);
    }
    for (int k = 0; k < n; k++) out_vals[k] = sgm_parse_prim(tags[k], toks[k]);
    free(toks);
    return;
  }
  size_t mlen = strlen(mask), hlen = strlen(line), mpos = 0, lpos = 0;
  int auto_idx = 0, has_auto = 0, has_pos = 0, ph_count = 0, prev_end = -1;
  typedef struct { int is_ph; int idx; const char *lit; size_t llen; } mpart_t;
  mpart_t *parts = (mpart_t*)malloc((mlen + 1) * sizeof(mpart_t));
  int np = 0;
  size_t lit_start = 0;
  while (mpos < mlen) {
    if (mask[mpos] == '{') {
      const char *close = strchr(mask + mpos + 1, '}');
      if (!close) { fprintf(stderr, "Runtime error: unclosed '{' in input mask\n"); exit(1); }
      if (prev_end == (int)mpos) { fprintf(stderr, "Runtime error: adjacent placeholders in input mask require a literal delimiter\n"); exit(1); }
      if (mpos > lit_start) { parts[np++] = (mpart_t){0, 0, mask + lit_start, mpos - lit_start}; }
      size_t ilen = (size_t)(close - (mask + mpos + 1));
      int idx = 0;
      if (ilen == 0) {
        if (has_pos || auto_idx >= n) { fprintf(stderr, "Runtime error: invalid '{}' placeholder in input mask\n"); exit(1); }
        has_auto = 1; idx = auto_idx++;
      } else {
        if (has_auto) { fprintf(stderr, "Runtime error: cannot mix '{}' and '{0}' in input mask\n"); exit(1); }
        has_pos = 1;
        for (size_t j = 0; j < ilen; j++) {
          char c = mask[mpos + 1 + j];
          if (c < '0' || c > '9') { fprintf(stderr, "Runtime error: invalid placeholder in input mask\n"); exit(1); }
          idx = idx * 10 + (c - '0');
        }
        if (idx < 0 || idx >= n) { fprintf(stderr, "Runtime error: placeholder index %d out of range\n", idx); exit(1); }
      }
      parts[np++] = (mpart_t){1, idx, NULL, 0};
      ph_count++;
      mpos = (size_t)(close - mask) + 1;
      lit_start = mpos;
      prev_end = (int)mpos;
    } else if (mask[mpos] == '}') {
      fprintf(stderr, "Runtime error: unmatched '}' in input mask\n"); exit(1);
    } else {
      mpos++;
    }
  }
  if (mpos > lit_start) { parts[np++] = (mpart_t){0, 0, mask + lit_start, mpos - lit_start}; }
  if (ph_count == 0) { fprintf(stderr, "Runtime error: input mask must contain at least one placeholder\n"); exit(1); }
  for (int i = 0; i < np; i++) {
    if (!parts[i].is_ph) {
      if (lpos + parts[i].llen > hlen || strncmp(line + lpos, parts[i].lit, parts[i].llen) != 0) {
        fprintf(stderr, "Runtime error: input \"%s\" does not match mask delimiter at position %zu\n", line, lpos);
        exit(1);
      }
      lpos += parts[i].llen;
    } else {
      size_t end_pos = hlen;
      if (i + 1 < np) {
        char *dlit = (char*)malloc(parts[i + 1].llen + 1);
        memcpy(dlit, parts[i + 1].lit, parts[i + 1].llen); dlit[parts[i + 1].llen] = '\0';
        const char *found = strstr(line + lpos, dlit);
        free(dlit);
        if (!found) { fprintf(stderr, "Runtime error: input \"%s\" is missing mask delimiter\n", line); exit(1); }
        end_pos = (size_t)(found - line);
      }
      size_t slen = end_pos - lpos;
      char *sub = (char*)malloc(slen + 1);
      memcpy(sub, line + lpos, slen); sub[slen] = '\0';
      out_vals[parts[i].idx] = sgm_parse_prim(tags[parts[i].idx], sub);
      free(sub);
      lpos = end_pos;
    }
  }
  free(parts);
  if (lpos != hlen) {
    fprintf(stderr, "Runtime error: unexpected trailing input \"%s\" after matching mask in \"%s\"\n", line + lpos, line);
    exit(1);
  }
}

__attribute__((unused)) static const char* sgm_read_block(void) {
  fflush(stdout);
  size_t cap = 128, len = 0;
  char *buf = (char*)malloc(cap);
  int c;
  while ((c = fgetc(stdin)) != EOF) {
    if (len + 1 >= cap) { cap *= 2; buf = (char*)realloc(buf, cap); }
    buf[len++] = (char)c;
  }
  buf[len] = '\0';
  return buf;
}

__attribute__((unused)) static void sgm_print_str(const char *s) { fputs(s, stdout); fflush(stdout); }
__attribute__((unused)) static void sgm_print_i64(int64_t v) { printf("%" PRId64, v); fflush(stdout); }
__attribute__((unused)) static void sgm_print_f32(float v) { printf("%.6g", (double)v); fflush(stdout); }
__attribute__((unused)) static void sgm_print_f64(double v) { printf("%.15g", v); fflush(stdout); }
__attribute__((unused)) static void sgm_print_dec(sgm_decimal_t v) { fputs(sgm_fmt_dec(v), stdout); fflush(stdout); }
__attribute__((unused)) static void sgm_print_bool(bool v) { fputs(v ? "true" : "false", stdout); fflush(stdout); }
__attribute__((unused)) static void sgm_print_newline(void) { putchar('\n'); fflush(stdout); }
|}
