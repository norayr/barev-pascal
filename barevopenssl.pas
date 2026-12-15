unit BarevOpenSSL;

{$mode objfpc}{$H+}

interface

uses ctypes;

const
  {$ifdef android}
  CryptoLib = 'barevssl';
  SslLib = 'barevssl';
  {$else}
  CryptoLib = 'crypto';
  SslLib = 'ssl';
  {$endif}

  NID_ED25519 = 1087;
  MBSTRING_ASC = $1001;
  X509_V_ERR_CERT_REJECTED = 28;
  TLS1_3_VERSION = $0304;
  SSL_VERIFY_PEER = 1;
  SSL_VERIFY_FAIL_IF_NO_PEER_CERT = 2;
  SSL_CTRL_SET_MSG_CALLBACK_ARG = 16;
  SSL_CTRL_SET_SESS_CACHE_MODE = 44;
  SSL_CTRL_SET_MAX_CERT_LIST = 51;
  SSL_CTRL_SET_GROUPS_LIST = 92;
  SSL_CTRL_SET_SIGALGS_LIST = 98;
  SSL_CTRL_SET_MIN_PROTO_VERSION = 123;
  SSL_CTRL_SET_MAX_PROTO_VERSION = 124;
  SSL_ERROR_WANT_READ = 2;
  SSL_ERROR_WANT_WRITE = 3;
  SSL_ERROR_ZERO_RETURN = 6;
  SSL3_RT_HANDSHAKE = 22;
  SSL3_MT_CERTIFICATE = 11;
  BIO_TYPE_SOURCE_SINK = $0400;
  BIO_CTRL_FLUSH = 11;
  BIO_C_GET_FD = 105;
  BIO_FLAGS_READ = 1;
  BIO_FLAGS_WRITE = 2;
  BIO_FLAGS_RWS = 7;
  BIO_FLAGS_SHOULD_RETRY = 8;
  EVP_CTRL_GCM_SET_IVLEN = $09;
  EVP_CTRL_GCM_GET_TAG = $10;
  EVP_CTRL_GCM_SET_TAG = $11;

type
  TVerifyCertificate = function(Store, Arg: Pointer): cint; cdecl;
  TMessageCallback = procedure(Sent, Version, Kind: cint; Data: PByte;
    Size: csize_t; SSL, Arg: Pointer); cdecl;
  TBioTransfer = function(Bio, Data: Pointer; Size: cint): cint; cdecl;
  TBioControl = function(Bio: Pointer; Cmd: cint; Value: clong; Data: Pointer): clong; cdecl;

{$push}
{$calling cdecl}
procedure ERR_clear_error; external CryptoLib;
function ERR_get_error: culong; external CryptoLib;
procedure ERR_error_string_n(Code: culong; Text: PChar; Size: csize_t); external CryptoLib;
procedure OPENSSL_cleanse(Data: Pointer; Size: csize_t); external CryptoLib;
function CRYPTO_memcmp(A, B: Pointer; Size: csize_t): cint; external CryptoLib;
function RAND_priv_bytes(Data: Pointer; Size: cint): cint; external CryptoLib;
function RAND_bytes(Data: Pointer; Size: cint): cint; external CryptoLib;
function EVP_PKEY_new_raw_private_key(Kind: cint; Engine, Data: Pointer; Size: csize_t): Pointer; external CryptoLib;
function EVP_PKEY_get_raw_public_key(Key, Data: Pointer; var Size: csize_t): cint; external CryptoLib;
function EVP_PKEY_is_a(Key: Pointer; Name: PChar): cint; external CryptoLib;
procedure EVP_PKEY_free(Key: Pointer); external CryptoLib;
function SHA256(Data: Pointer; Size: csize_t; Digest: Pointer): Pointer; external CryptoLib;
function PKCS5_PBKDF2_HMAC(Password: PChar; PasswordLength: cint;
  Salt: PByte; SaltLength: cint; Iterations: cint; Digest: Pointer;
  KeyLength: cint; Key: PByte): cint; external CryptoLib;
function EVP_sha256: Pointer; external CryptoLib;
function EVP_aes_256_gcm: Pointer; external CryptoLib;
function EVP_CIPHER_CTX_new: Pointer; external CryptoLib;
procedure EVP_CIPHER_CTX_free(Context: Pointer); external CryptoLib;
function EVP_CIPHER_CTX_ctrl(Context: Pointer; Kind: cint; Argument: cint;
  Data: Pointer): cint; external CryptoLib;
function EVP_EncryptInit_ex(Context, Cipher: Pointer; Engine: Pointer;
  Key, IV: PByte): cint; external CryptoLib;
function EVP_EncryptUpdate(Context, Output: PByte; var OutputLength: cint;
  Input: PByte; InputLength: cint): cint; external CryptoLib;
function EVP_EncryptFinal_ex(Context, Output: PByte; var OutputLength: cint): cint; external CryptoLib;
function EVP_DecryptInit_ex(Context, Cipher: Pointer; Engine: Pointer;
  Key, IV: PByte): cint; external CryptoLib;
function EVP_DecryptUpdate(Context, Output: PByte; var OutputLength: cint;
  Input: PByte; InputLength: cint): cint; external CryptoLib;
function EVP_DecryptFinal_ex(Context, Output: PByte; var OutputLength: cint): cint; external CryptoLib;

function X509_new: Pointer; external CryptoLib;
procedure X509_free(Cert: Pointer); external CryptoLib;
function X509_set_version(Cert: Pointer; Version: clong): cint; external CryptoLib;
function X509_get_serialNumber(Cert: Pointer): Pointer; external CryptoLib;
function ASN1_INTEGER_set_uint64(Value: Pointer; Number: QWord): cint; external CryptoLib;
function X509_getm_notBefore(Cert: Pointer): Pointer; external CryptoLib;
function X509_getm_notAfter(Cert: Pointer): Pointer; external CryptoLib;
function X509_gmtime_adj(Time: Pointer; Seconds: clong): Pointer; external CryptoLib;
function X509_set_pubkey(Cert, Key: Pointer): cint; external CryptoLib;
function X509_get0_pubkey(Cert: Pointer): Pointer; external CryptoLib;
function X509_get_subject_name(Cert: Pointer): Pointer; external CryptoLib;
function X509_NAME_add_entry_by_txt(Name: Pointer; Field: PChar; Kind: cint;
  Value: PChar; Len, Loc, Flags: cint): cint; external CryptoLib;
function X509_set_issuer_name(Cert, Name: Pointer): cint; external CryptoLib;
function X509_sign(Cert, Key, Digest: Pointer): cint; external CryptoLib;
function X509_get_signature_nid(Cert: Pointer): cint; external CryptoLib;
function X509_self_signed(Cert: Pointer; Verify: cint): cint; external CryptoLib;
function X509_STORE_CTX_get0_cert(Store: Pointer): Pointer; external CryptoLib;
function X509_STORE_CTX_get0_store(Store: Pointer): Pointer; external CryptoLib;
procedure X509_STORE_CTX_set_error(Store: Pointer; Error: cint); external CryptoLib;
function X509_STORE_add_cert(Store, Cert: Pointer): cint; external CryptoLib;
function X509_verify_cert(Store: Pointer): cint; external CryptoLib;
function i2d_X509(Cert: Pointer; Dest: PPByte): cint; external CryptoLib;

function BIO_get_new_index: cint; external CryptoLib;
function BIO_meth_new(Kind: cint; Name: PChar): Pointer; external CryptoLib;
procedure BIO_meth_free(Method: Pointer); external CryptoLib;
function BIO_meth_set_read(Method: Pointer; Callback: TBioTransfer): cint; external CryptoLib;
function BIO_meth_set_write(Method: Pointer; Callback: TBioTransfer): cint; external CryptoLib;
function BIO_meth_set_ctrl(Method: Pointer; Callback: TBioControl): cint; external CryptoLib;
function BIO_new(Method: Pointer): Pointer; external CryptoLib;
procedure BIO_set_data(Bio, Data: Pointer); external CryptoLib;
function BIO_get_data(Bio: Pointer): Pointer; external CryptoLib;
procedure BIO_set_init(Bio: Pointer; Ready: cint); external CryptoLib;
procedure BIO_set_flags(Bio: Pointer; Flags: cint); external CryptoLib;
procedure BIO_clear_flags(Bio: Pointer; Flags: cint); external CryptoLib;

function TLS_method: Pointer; external SslLib;
function SSL_CTX_new(Method: Pointer): Pointer; external SslLib;
procedure SSL_CTX_free(Ctx: Pointer); external SslLib;
function SSL_CTX_ctrl(Ctx: Pointer; Cmd: cint; Value: clong; Arg: Pointer): clong; external SslLib;
function SSL_CTX_set_ciphersuites(Ctx: Pointer; Names: PChar): cint; external SslLib;
function SSL_CTX_use_certificate(Ctx, Cert: Pointer): cint; external SslLib;
function SSL_CTX_use_PrivateKey(Ctx, Key: Pointer): cint; external SslLib;
function SSL_CTX_check_private_key(Ctx: Pointer): cint; external SslLib;
function SSL_CTX_set_num_tickets(Ctx: Pointer; Count: csize_t): cint; external SslLib;
procedure SSL_CTX_set_verify(Ctx: Pointer; Mode: cint; Callback: Pointer); external SslLib;
procedure SSL_CTX_set_cert_verify_callback(Ctx: Pointer; Callback: TVerifyCertificate; Arg: Pointer); external SslLib;
procedure SSL_CTX_set_msg_callback(Ctx: Pointer; Callback: TMessageCallback); external SslLib;
function SSL_new(Ctx: Pointer): Pointer; external SslLib;
procedure SSL_free(SSL: Pointer); external SslLib;
procedure SSL_set_bio(SSL, ReadBio, WriteBio: Pointer); external SslLib;
procedure SSL_set_connect_state(SSL: Pointer); external SslLib;
procedure SSL_set_accept_state(SSL: Pointer); external SslLib;
function SSL_get_certificate(SSL: Pointer): Pointer; external SslLib;
function SSL_do_handshake(SSL: Pointer): cint; external SslLib;
function SSL_get_error(SSL: Pointer; Ret: cint): cint; external SslLib;
function SSL_pending(SSL: Pointer): cint; external SslLib;
function SSL_read(SSL, Data: Pointer; Size: cint): cint; external SslLib;
function SSL_write(SSL, Data: Pointer; Size: cint): cint; external SslLib;
{$pop}

implementation
end.
