// CINCO & PIEDAD
// BNO1
// MACHINE PROBLEM - C TRANSLATOR

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// INITIALIZE //
#define MAX_TOKENS 128
#define MAX_SYMBOLS 128
#define MAX_INST 1024
#define CELLBUF 8192

typedef enum { TOKEN_KEYWORD, TOKEN_IDENTIFIER, TOKEN_INTEGER, TOKEN_OPERATOR, TOKEN_ERROR } TokenType;
typedef struct { TokenType type; char value[64]; } Token;
typedef struct { char name[32]; int reg_num; } Symbol;
typedef struct { char text[128]; } Instr;

Symbol symbol_table[MAX_SYMBOLS];
int symbol_count = 0;
int next_reg = 1;

const char *operators = "+-*/=(),;()";
const char *keywords[] = {"int", NULL};

Instr instructions[MAX_INST];
int inst_count = 0;

// --- opcode/funct map ---
enum {
    OP_DADDIU = 25,
    FUNCT_DADDU = 45,
    FUNCT_DSUBU = 47,
    FUNCT_DMULTU = 25,
    FUNCT_DDIVU = 27,
    FUNCT_MFLO = 18
};

// global output file pointer
FILE *out_fp = NULL;

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// HELPER FUNCTIONS //
int is_keyword(const char *w) {
    for (int i = 0; keywords[i]; i++)
        if (!strcmp(keywords[i], w)) return 1;
    return 0;
}

int is_valid_id(const char *s) {
    if (!s || !s[0]) return 0;
    if (!isalpha((unsigned char)s[0]) && s[0] != '_') return 0;
    for (s++; *s; s++)
        if (!isalnum((unsigned char)*s) && *s != '_') return 0;
    return 1;
}

int symbol_exists(const char *name) {
    for (int i = 0; i < symbol_count; i++)
        if (!strcmp(symbol_table[i].name, name)) return 1;
    return 0;
}

int get_reg(const char *name) {
    for (int i = 0; i < symbol_count; i++)
        if (!strcmp(symbol_table[i].name, name)) return symbol_table[i].reg_num;
    // allocate new
    symbol_table[symbol_count].reg_num = next_reg++;
    strcpy(symbol_table[symbol_count].name, name);
    return symbol_table[symbol_count++].reg_num;
}

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// TOKENIZER //
int tokenize(const char *line, Token tokens[]) {
    int n = 0;
    while (*line) {
        if (isspace((unsigned char)*line)) { line++; continue; }

        if (strchr("+-*/=(),;", *line)) {
            tokens[n].type = TOKEN_OPERATOR;
            tokens[n].value[0] = *line++;
            tokens[n++].value[1] = '\0';
            continue;
        }

        if (isdigit((unsigned char)*line)) {
            int i = 0;
            while (isdigit((unsigned char)*line)) {
                if (i < (int)sizeof(tokens[n].value)-1) tokens[n].value[i++] = *line;
                line++;
            }
            tokens[n].value[i] = '\0';
            tokens[n++].type = TOKEN_INTEGER;
            continue;
        }

        if (isalpha((unsigned char)*line) || *line == '_') {
            int i = 0;
            while ((isalnum((unsigned char)*line) || *line == '_') &&
                   i < (int)sizeof(tokens[n].value)-1) {
                tokens[n].value[i++] = *line++;
            }
            tokens[n].value[i] = '\0';
            tokens[n].type = is_keyword(tokens[n].value)
                             ? TOKEN_KEYWORD
                             : TOKEN_IDENTIFIER;
            n++;
            continue;
        }

        // unknown char
        tokens[n].type = TOKEN_ERROR;
        tokens[n].value[0] = *line++;
        tokens[n].value[1] = '\0';
        n++;
    }
    return n;
}

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// EXPRESSION PARSER //
const char *parse_expr(Token tokens[], int *i, int n);

const char *reg_str_from_num(int r) {
    static char tmp[16];
    snprintf(tmp, sizeof(tmp), "R%d", r);
    return tmp;
}

const char *parse_factor(Token tokens[], int *i, int n, char *error) {
    if (*i >= n) { *error = 1; return NULL; }
    Token t = tokens[*i];

    if (t.type == TOKEN_INTEGER) {
        int r = get_reg(t.value); // load immed into reg for simplicity
        snprintf(instructions[inst_count++].text, sizeof(instructions[0].text),
                 "daddiu R%d, $zero, %s", r, t.value);
        (*i)++;
        return strdup(reg_str_from_num(r));
    }

    if (t.type == TOKEN_IDENTIFIER) {
        if (!symbol_exists(t.value)) { *error = 2; return NULL; } // undeclared
        int r = get_reg(t.value);
        (*i)++;
        return strdup(reg_str_from_num(r));
    }

    if (t.type == TOKEN_OPERATOR && strcmp(t.value, "(") == 0) {
        (*i)++;
        const char *reg = parse_expr(tokens, i, n);
        if (*i >= n ||
            !(tokens[*i].type == TOKEN_OPERATOR && strcmp(tokens[*i].value, ")") == 0)) {
            *error = 1; return NULL; // missing ')'
        }
        (*i)++;
        return reg;
    }

    *error = 1;
    return NULL;
}

const char *parse_term(Token tokens[], int *i, int n, char *error) {
    const char *left = parse_factor(tokens, i, n, error);
    if (*error) return NULL;

    // adjacency check (e.g., "a b", "2(")
    if (*i < n) {
        Token prev = tokens[*i - 1];
        Token curr = tokens[*i];
        if ((prev.type == TOKEN_INTEGER || prev.type == TOKEN_IDENTIFIER ||
             (prev.type == TOKEN_OPERATOR && strcmp(prev.value, ")") == 0)) &&
            (curr.type == TOKEN_INTEGER || curr.type == TOKEN_IDENTIFIER ||
             (curr.type == TOKEN_OPERATOR && strcmp(curr.value, "(") == 0))) {
            *error = 1;
            return NULL;
        }
    }

    while (*i < n &&
           tokens[*i].type == TOKEN_OPERATOR &&
           (strcmp(tokens[*i].value, "*") == 0 ||
            strcmp(tokens[*i].value, "/") == 0)) {
        char op = tokens[*i].value[0];
        (*i)++;
        const char *right = parse_factor(tokens, i, n, error);
        if (*error) return NULL;

        // adjacency re-check
        if (*i < n) {
            Token prev = tokens[*i - 1];
            Token curr = tokens[*i];
            if ((prev.type == TOKEN_INTEGER || prev.type == TOKEN_IDENTIFIER ||
                 (prev.type == TOKEN_OPERATOR && strcmp(prev.value, ")") == 0)) &&
                (curr.type == TOKEN_INTEGER || curr.type == TOKEN_IDENTIFIER ||
                 (curr.type == TOKEN_OPERATOR && strcmp(curr.value, "(") == 0))) {
                *error = 1;
                return NULL;
            }
        }

        int rd = get_reg("tmp");
        if (op == '*') {
            snprintf(instructions[inst_count++].text, sizeof(instructions[0].text),
                     "dmultu %s, %s", left, right);
            snprintf(instructions[inst_count++].text, sizeof(instructions[0].text),
                     "mflo R%d", rd);
        } else {
            snprintf(instructions[inst_count++].text, sizeof(instructions[0].text),
                     "ddivu %s, %s", left, right);
            snprintf(instructions[inst_count++].text, sizeof(instructions[0].text),
                     "mflo R%d", rd);
        }

        static char tmpbuf[16];
        snprintf(tmpbuf, sizeof(tmpbuf), "R%d", rd);
        left = strdup(tmpbuf);
    }
    return left;
}

const char *parse_expr(Token tokens[], int *i, int n) {
    char error = 0;
    const char *left = parse_term(tokens, i, n, &error);
    if (error) return NULL;

    while (*i < n &&
           tokens[*i].type == TOKEN_OPERATOR &&
           (strcmp(tokens[*i].value, "+") == 0 ||
            strcmp(tokens[*i].value, "-") == 0)) {
        char op = tokens[*i].value[0];
        (*i)++;
        const char *right = parse_term(tokens, i, n, &error);
        if (error) return NULL;

        int rd = get_reg("tmp");
        if (op == '+') {
            snprintf(instructions[inst_count++].text, sizeof(instructions[0].text),
                     "daddu R%d, %s, %s", rd, left, right);
        } else {
            snprintf(instructions[inst_count++].text, sizeof(instructions[0].text),
                     "dsubu R%d, %s, %s", rd, left, right);
        }

        static char tmpbuf[16];
        snprintf(tmpbuf, sizeof(tmpbuf), "R%d", rd);
        left = strdup(tmpbuf);
    }
    return left;
}

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// ENCODING HELPERS //
int parse_R(const char *s) {
    if (!s) return -1;
    if (s[0] != 'R') return -1;
    int v = atoi(s+1);
    if (v <= 0) return -1;
    return v;
}

void word_to_binstr(unsigned int w, char *out) {
    for (int i = 31; i >= 0; --i)
        out[31-i] = ((w >> i) & 1) ? '1' : '0';
    out[32] = '\0';
}

unsigned int encode_instruction(const char *inst) {
    char buf[128];
    strncpy(buf, inst, sizeof(buf)-1);
    buf[127] = '\0';

    char *tok = strtok(buf, " ,");
    if (!tok) return 0;

    if (strcmp(tok, "daddiu") == 0) {
        char *rstr = strtok(NULL, " ,");
        (void)strtok(NULL, " ,"); // $zero (ignored positionally)
        char *imm = strtok(NULL, " ,");
        int rt = parse_R(rstr);
        int rs = 0;
        unsigned int opcode = OP_DADDIU;
        unsigned int machine =
            (opcode << 26) |
            (rs << 21) |
            (rt << 16) |
            (((unsigned int)atoi(imm)) & 0xFFFF);
        return machine;
    } else if (strcmp(tok, "daddu") == 0 || strcmp(tok, "dsubu") == 0) {
        char *rd_s = strtok(NULL, " ,");
        char *rs_s = strtok(NULL, " ,");
        char *rt_s = strtok(NULL, " ,");
        int rd = parse_R(rd_s);
        int rs = (rs_s[0] == '$') ? 0 : parse_R(rs_s);
        int rt = (rt_s[0] == '$') ? 0 : parse_R(rt_s);
        unsigned int opcode = 0;
        unsigned int funct =
            (strcmp(tok, "daddu") == 0) ? FUNCT_DADDU : FUNCT_DSUBU;
        unsigned int machine =
            (opcode << 26) |
            (rs << 21) |
            (rt << 16) |
            (rd << 11) |
            (funct & 0x3F);
        return machine;
    } else if (strcmp(tok, "dmultu") == 0 || strcmp(tok, "ddivu") == 0) {
        char *rs_s = strtok(NULL, " ,");
        char *rt_s = strtok(NULL, " ,");
        int rs = parse_R(rs_s);
        int rt = parse_R(rt_s);
        unsigned int opcode = 0;
        unsigned int funct =
            (strcmp(tok, "dmultu") == 0) ? FUNCT_DMULTU : FUNCT_DDIVU;
        unsigned int machine =
            (opcode << 26) |
            (rs << 21) |
            (rt << 16) |
            (funct & 0x3F);
        return machine;
    } else if (strcmp(tok, "mflo") == 0) {
        char *rd_s = strtok(NULL, " ,");
        int rd = parse_R(rd_s);
        unsigned int opcode = 0;
        unsigned int funct = FUNCT_MFLO;
        unsigned int machine =
            (opcode << 26) |
            (0 << 21) |
            (0 << 16) |
            (rd << 11) |
            (funct & 0x3F);
        return machine;
    }

    return 0;
}

void build_cells_for_range(int start_inst, int end_inst,
                           char *mips_cell, char *bin_cell, char *hex_cell) {
    mips_cell[0] = '\0';
    bin_cell[0] = '\0';
    hex_cell[0] = '\0';

    for (int k = start_inst; k <= end_inst; ++k) {
        unsigned int word = encode_instruction(instructions[k].text);
        char bin[33];
        word_to_binstr(word, bin);
        char hex[12];
        snprintf(hex, sizeof(hex), "0x%08X", word);

        if (k > start_inst) {
            strcat(mips_cell, "\n");
            strcat(bin_cell, "\n");
            strcat(hex_cell, "\n");
        }
        strcat(mips_cell, instructions[k].text);
        strcat(bin_cell, bin);
        strcat(hex_cell, hex);
    }
}

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// PARSE LINE //
void parse_line(const char *line, int line_no) {
    Token t[MAX_TOKENS];
    int n = tokenize(line, t);
    if (n == 0) return;

    int i = 0;
    char remarks[128] = "VALID STATEMENT";
    int inst_before = inst_count;

    if (t[i].type == TOKEN_KEYWORD && is_keyword(t[i].value)) {
        // declaration possibly multiple vars
        i++;
        int declared_any = 0;

        while (i < n) {
            if (t[i].type == TOKEN_IDENTIFIER) {
                if (!is_valid_id(t[i].value)) {
                    strcpy(remarks, "[ERROR] Invalid Variable Name");
                    goto error_out;
                }

                char varbuf[64];
                strcpy(varbuf, t[i].value);
                get_reg(varbuf);
                declared_any = 1;
                i++;

                if (i < n && t[i].type == TOKEN_IDENTIFIER) {
                    strcpy(remarks, "[ERROR] Invalid Variable Name");
                    goto error_out;
                }

                if (i < n && t[i].type == TOKEN_OPERATOR &&
                    strcmp(t[i].value, "=") == 0) {
                    i++;
                    const char *reg = parse_expr(t, &i, n);
                    if (!reg) {
                        strcpy(remarks, "[ERROR] Invalid Expression");
                        goto error_out;
                    }
                    int dest = get_reg(varbuf);
                    snprintf(instructions[inst_count++].text,
                             sizeof(instructions[0].text),
                             "daddu R%d, %s, $zero", dest, reg);
                }

                if (i < n && t[i].type == TOKEN_OPERATOR &&
                    strcmp(t[i].value, ",") == 0) {
                    i++;
                    continue;
                } else if (i < n && t[i].type == TOKEN_OPERATOR &&
                           strcmp(t[i].value, ";") == 0) {
                    break;
                } else {
                    // tolerate end, but not extra junk
                    i++;
                }
            } else if (t[i].type == TOKEN_OPERATOR &&
                       strcmp(t[i].value, ";") == 0) {
                break;
            } else {
                strcpy(remarks, "[ERROR] Invalid Declaration Syntax");
                goto error_out;
            }
        }

        if (!declared_any) {
            strcpy(remarks, "[ERROR] Invalid Declaration Syntax");
            goto error_out;
        }
    }
    else if (t[i].type == TOKEN_IDENTIFIER &&
             is_valid_id(t[i].value)) {
        const char *dest = t[i].value;
        i++;

        if (!symbol_exists(dest)) {
            strcpy(remarks, "[ERROR] Undeclared Variable");
            goto error_out;
        }

        if (i >= n ||
            !(t[i].type == TOKEN_OPERATOR &&
              strcmp(t[i].value, "=") == 0)) {
            strcpy(remarks, "Syntax error / missing '='");
            goto error_out;
        }
        i++;

        const char *reg = parse_expr(t, &i, n);
        if (!reg) {
            strcpy(remarks, "[ERROR] Invalid Expression");
            goto error_out;
        }

        int d = get_reg(dest);
        snprintf(instructions[inst_count++].text,
                 sizeof(instructions[0].text),
                 "daddu R%d, %s, $zero", d, reg);
    }
    else {
        strcpy(remarks, "[ERROR] Invalid Syntax");
        goto error_out;
    }

    {
        int start_inst = inst_before;
        int end_inst = inst_count - 1;
        char mips_cell[CELLBUF];
        char bin_cell[CELLBUF];
        char hex_cell[CELLBUF];

        if (start_inst <= end_inst) {
            build_cells_for_range(start_inst, end_inst,
                                  mips_cell, bin_cell, hex_cell);
        } else {
            strcpy(mips_cell, "---");
            strcpy(bin_cell, "---");
            strcpy(hex_cell, "---");
        }

        char *m_lines[256], *b_lines[256], *h_lines[256];
        int m_c = 0, b_c = 0, h_c = 0;

        char tmpm[CELLBUF], tmpb[CELLBUF], tmph[CELLBUF];
        strncpy(tmpm, mips_cell, CELLBUF-1); tmpm[CELLBUF-1] = 0;
        strncpy(tmpb, bin_cell, CELLBUF-1); tmpb[CELLBUF-1] = 0;
        strncpy(tmph, hex_cell, CELLBUF-1); tmph[CELLBUF-1] = 0;

        char *p;
        p = strtok(tmpm, "\n");
        while (p && m_c < 256) { m_lines[m_c++] = p; p = strtok(NULL, "\n"); }

        p = strtok(tmpb, "\n");
        while (p && b_c < 256) { b_lines[b_c++] = p; p = strtok(NULL, "\n"); }

        p = strtok(tmph, "\n");
        while (p && h_c < 256) { h_lines[h_c++] = p; p = strtok(NULL, "\n"); }

        int rows = m_c;
        if (b_c > rows) rows = b_c;
        if (h_c > rows) rows = h_c;
        if (rows == 0) rows = 1;

        char display_stmt[64];
        strncpy(display_stmt, line, 63);
        display_stmt[63] = 0;

        // first row
        fprintf(out_fp,
                "| %-3d | %-25s | %-30s | %-32s | %-10s | %-30s |\n",
                line_no,
                display_stmt,
                (m_c > 0 ? m_lines[0] : "---"),
                (b_c > 0 ? b_lines[0] : "---"),
                (h_c > 0 ? h_lines[0] : "---"),
                "VALID STATEMENT");

        // continuation rows
        for (int r = 1; r < rows; ++r) {
            fprintf(out_fp,
                    "| %-3s | %-25s | %-30s | %-32s | %-10s | %-30s |\n",
                    "",
                    "",
                    (r < m_c ? m_lines[r] : ""),
                    (r < b_c ? b_lines[r] : ""),
                    (r < h_c ? h_lines[r] : ""),
                    "");
        }

        return;
    }

error_out:
    fprintf(out_fp,
            "| %-3d | %-25s | %-30s | %-32s | %-10s | %-30s |\n",
            line_no, line, "---", "---", "---", remarks);
    return;
}

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// MAIN //
int main() {
    FILE *file = fopen("input.txt", "r");
    if (!file) {
        printf("Error: cannot open input.txt\n");
        return 1;
    }

    out_fp = fopen("output.txt", "w");
    if (!out_fp) {
        printf("Error: cannot create output.txt\n");
        fclose(file);
        return 1;
    }

    fprintf(out_fp,
            "\n| Ln  | C Statement               | MIPS64 Equivalent              | Binary                           | Hex        | Remarks                        |\n");
    fprintf(out_fp,
            "-----------------------------------------------------------------------------------------------------------------------------------------------------\n");

    char linebuf[512];
    int line_no = 1;

    while (fgets(linebuf, sizeof(linebuf), file)) {
        linebuf[strcspn(linebuf, "\n")] = '\0';

        // skip empty/whitespace-only lines
        char *p = linebuf;
        while (*p && isspace((unsigned char)*p)) p++;
        if (*p == '\0') {
            line_no++;
            continue;
        }

        parse_line(linebuf, line_no++);
    }

    fclose(file);
    fclose(out_fp);
    return 0;
}
