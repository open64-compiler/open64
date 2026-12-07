unsigned long lp64d_sync_fence(void)
{
    __sync_synchronize();
    return 73;
}
