use vodozemac::megolm::{GroupSession, InboundGroupSession, SessionConfig};

fn main() {
    let config = SessionConfig::version_1();
    let mut sender = GroupSession::new(config);
    let mut receiver = InboundGroupSession::new(&sender.session_key(), config);
    let body = sender.encrypt(b"ac082 synthetic encrypted content");
    let receipt = receiver.decrypt(&body).expect("functional fixture decrypt");
    assert_eq!(receipt.plaintext, b"ac082 synthetic encrypted content");
    println!("{}\t{}", sender.session_id(), body.to_base64());
}
