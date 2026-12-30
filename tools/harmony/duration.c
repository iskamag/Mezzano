#include <xmp.h>

/* Keep the ABI and the variable-length sequence array on libxmp's side. */
int module_duration_ms(xmp_context context)
{
    struct xmp_module_info info;
    xmp_get_module_info(context, &info);
    return info.num_sequences ? info.seq_data[0].duration : 0;
}
