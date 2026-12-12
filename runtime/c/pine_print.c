#include <stdio.h>
#include <string.h>

int pine_print(const char* s) {
    return printf("%s", s);
}

int pine_print_int(int d) {
    return printf("%d", d);
}

int pine_print_cstr(const char* str) {
    for (int i=0; i<strlen(str) + 1; i++) {
        printf("%c", str[i]);
    }
    return 0;
}
