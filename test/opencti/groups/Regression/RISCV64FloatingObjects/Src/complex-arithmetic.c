typedef _Complex float cf;
typedef _Complex double cd;

cf mul_c4(cf left, cf right) { return left * right; }
cf div_c4(cf left, cf right) { return left / right; }
cd mul_c8(cd left, cd right) { return left * right; }
cd div_c8(cd left, cd right) { return left / right; }

void mul_c8_memory(cd *out, const cd *left, const cd *right)
{
    *out = *left * *right;
}
