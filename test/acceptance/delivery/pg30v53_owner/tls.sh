#!/bin/sh
set -eu
umask 077
openssl req -x509 -newkey rsa:2048 -nodes -keyout ca.key -out ca.pem -days 1 -subj /CN=labCA -addext 'basicConstraints=critical,CA:TRUE'
for n in client server;do
 openssl req -newkey rsa:2048 -nodes -keyout $n.key -out $n.csr -subj /CN=$n
 printf 'subjectAltName=DNS:localhost\nextendedKeyUsage=%sAuth\n' "$n" >$n.cnf
 openssl x509 -req -in $n.csr -CA ca.pem -CAkey ca.key -CAcreateserial -out $n.pem -days 1 -extfile $n.cnf
done
openssl x509 -in client.pem -outform DER -out client.der
