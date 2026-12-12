#include <stdio.h>
#include <stdlib.h>

const char* pine_read_line_stdin(char *prompt) {
    char* input = (char *)malloc(1024 * sizeof(char));
    printf("%s", prompt);
    scanf("%s", input);
    return input;
}


const int pine_read_line_int_stdin(char *prompt) {
    int digit = 0;
    printf("%s", prompt);
    scanf("%d", &digit);
    return digit;
}
