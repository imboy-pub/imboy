-module(eqwalizer_types).
-export_type(['crypto:pk_encrypt_decrypt_opts'/0]).

% OTP 28/29's option type omits SHA-256 which the API already accepts.
% Correct only the two digest fields; keep the rest of the OTP type.
-type 'crypto:pk_encrypt_decrypt_opts'() ::
    [
        {rsa_padding,
            rsa_pkcs1_padding | rsa_pkcs1_oaep_padding | rsa_x931_padding | rsa_no_padding}
        | {signature_md, atom()}
        | {rsa_mgf1_md, sha | sha256}
        | {rsa_oaep_label, binary()}
        | {rsa_oaep_md, sha | sha256}
    ]
    | [{rsa_pad, rsa_pkcs1_padding | rsa_pkcs1_oaep_padding | rsa_x931_padding | rsa_no_padding}]
    | rsa_pkcs1_padding
    | rsa_pkcs1_oaep_padding
    | rsa_x931_padding
    | rsa_no_padding.
