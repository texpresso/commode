// Target dependent layouts: compare the output for each -target.
// Array lengths are folded, which exposes the value of each expression.

char size_of_long[sizeof(long)];
char size_of_pointer[sizeof(void *)];
char size_of_long_double[sizeof(long double)];
char align_of_long_long[_Alignof(long long)];
char align_of_double[_Alignof(double)];
char char_is_signed[1 + ((char)-1 < 0)];
char size_of_wide_string[sizeof(L"\U0001F600")];
char size_of_va_list[sizeof(__builtin_va_list)];
unsigned long sizes = sizeof(int) + ((char *)0 - (char *)0) + L'a';

struct scalars { char c; long long ll; double d; long double ld; };
struct bitfields { char c; int : 0; char d; long long x : 40; short s : 9; };
struct unnamed { char c; int : 4; };
union bits { char a : 3; int b : 17; };
