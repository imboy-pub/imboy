#include "postgres.h"
#include "fmgr.h"
#include "varatt.h"
#include <openssl/evp.h>

PG_MODULE_MAGIC;
PG_FUNCTION_INFO_V1(imboy_verify_ed25519);

Datum
imboy_verify_ed25519(PG_FUNCTION_ARGS)
{
    bytea *key = PG_GETARG_BYTEA_PP(0);
    bytea *message = PG_GETARG_BYTEA_PP(1);
    bytea *sig = PG_GETARG_BYTEA_PP(2);
    EVP_PKEY *pub;
    EVP_MD_CTX *ctx;
    bool valid;

    if (VARSIZE_ANY_EXHDR(key) != 32 || VARSIZE_ANY_EXHDR(sig) != 64 ||
        VARSIZE_ANY_EXHDR(message) > 4096)
        PG_RETURN_BOOL(false);

    pub = EVP_PKEY_new_raw_public_key(EVP_PKEY_ED25519, NULL,
                                      (unsigned char *) VARDATA_ANY(key), 32);
    ctx = EVP_MD_CTX_new();
    valid = pub && ctx && EVP_DigestVerifyInit(ctx, NULL, NULL, NULL, pub) == 1 &&
        EVP_DigestVerify(ctx, (unsigned char *) VARDATA_ANY(sig), 64,
                        (unsigned char *) VARDATA_ANY(message), VARSIZE_ANY_EXHDR(message)) == 1;
    EVP_MD_CTX_free(ctx);
    EVP_PKEY_free(pub);
    PG_RETURN_BOOL(valid);
}
