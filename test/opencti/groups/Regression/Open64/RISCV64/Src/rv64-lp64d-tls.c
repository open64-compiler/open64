extern __thread unsigned long lp64d_tls_word __attribute__((tls_model("initial-exec")));

unsigned long lp64d_tls(void)
{
    return lp64d_tls_word;
}
