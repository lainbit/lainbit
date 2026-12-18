#include <HsFFI.h>
#include <jni.h>
#include <stddef.h>

JNIEXPORT jint JNICALL JNI_OnLoad(JavaVM *vm, void *reserved) {
    (void)vm;
    (void)reserved;
    hs_init(NULL, NULL);
    return JNI_VERSION_1_6;
}
