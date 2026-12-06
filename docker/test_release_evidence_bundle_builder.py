import datetime,hashlib,importlib.util,json,tarfile,tempfile,unittest,subprocess,sys
from pathlib import Path
ROOT=Path(__file__).resolve().parents[1]
SPEC=importlib.util.spec_from_file_location("builder",ROOT/"scripts/release/build_release_evidence_bundle.py")
B=importlib.util.module_from_spec(SPEC);SPEC.loader.exec_module(B)
class BundleBuilderTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name)
  a=self.root/"attachments/review.pdf";a.parent.mkdir();a.write_bytes(b"reviewed")
  self.refs=["ghcr.io/imboy-pub/imboy-backend@sha256:"+"a"*64,"ghcr.io/imboy-pub/imboy-admin@sha256:"+"b"*64,"ghcr.io/imboy-pub/imboy-widget@sha256:"+"c"*64,"ghcr.io/imboy-pub/imboy-pg18@sha256:"+"d"*64]
  reviews={k:{"status":"NOT_APPLICABLE_WITH_BASIS","basis":"test scope","responsible_party":"test-owner","verified_on":"2026-12-05","review_due_on":"2027-12-05"} for k in B.V.OBLIGATIONS}
  reviews["website_filing"]={"status":"READY","basis":"fixture","responsible_party":"test-owner","verified_on":"2026-12-05","review_due_on":"2027-12-05","material_valid_until":None,"evidence_path":"attachments/review.pdf","evidence_sha256":hashlib.sha256(b"reviewed").hexdigest()}
  self.data={"schema_version":1,"version":"1.2.3","images":self.refs,"operating_scope":"test only","public_disclosure":{"status":"APPROVED","reviewer":"test-reviewer","approved_on":"2026-12-05","scope":"test fixture files and metadata are public-safe"},"reviews":reviews};self.path=self.root/"release-evidence.json";self.path.write_text(json.dumps(self.data))
 def test_public_disclosure_approval_is_required(self):
  self.data.pop("public_disclosure");self.path.write_text(json.dumps(self.data))
  with self.assertRaisesRegex(ValueError,"public disclosure approval missing"):B.build(self.path,"1.2.3",self.refs,self.root/"blocked")
 def test_public_disclosure_must_be_explicit_and_complete(self):
  cases=[{"status":"PENDING","reviewer":"reviewer","approved_on":"2026-12-05","scope":"reviewed"},{"status":"APPROVED","reviewer":"","approved_on":"2026-12-05","scope":"reviewed"},{"status":"APPROVED","reviewer":"reviewer","approved_on":"2026-12-05","scope":""},{"status":"APPROVED","reviewer":"reviewer","approved_on":"invalid","scope":"reviewed"}]
  for value in cases:
   self.data["public_disclosure"]=value;self.path.write_text(json.dumps(self.data))
   with self.assertRaises(ValueError):B.build(self.path,"1.2.3",self.refs,self.root/"blocked")
  future_on=(datetime.date.today()+datetime.timedelta(days=1)).isoformat();self.data["public_disclosure"]={"status":"APPROVED","reviewer":"reviewer","approved_on":future_on,"scope":"reviewed"};self.path.write_text(json.dumps(self.data))
  with self.assertRaisesRegex(ValueError,"future"):B.build(self.path,"1.2.3",self.refs,self.root/"blocked")
 def test_exact_bundle_members(self):
  out=self.root/"bundle.tar.gz";B.build(self.path,"1.2.3",self.refs,out)
  with tarfile.open(out,"r:gz") as t:self.assertEqual(set(t.getnames()),{"release-evidence.json","attachments/review.pdf"})
 def test_generated_archive_is_accepted_by_promotion_unpacker(self):
  out=self.root/"imboy-release-evidence-1.2.3.tar.gz"
  B.build(self.path,"1.2.3",self.refs,out)
  destination=self.root/"unpacked"
  command=[sys.executable,str(ROOT/"scripts/release/prepare_release_evidence_bundle.py"),str(out),str(destination)]
  result=subprocess.run(command,capture_output=True,text=True,check=True)
  evidence_path=Path(result.stdout.strip())
  self.assertEqual(evidence_path,destination/"release-evidence.json")
  unpacked=json.loads(evidence_path.read_text())
  self.assertEqual(unpacked["version"],"1.2.3")
  self.assertEqual(unpacked["images"],self.refs)
  self.assertEqual(hashlib.sha256((destination/"attachments/review.pdf").read_bytes()).hexdigest(),unpacked["reviews"]["website_filing"]["evidence_sha256"])
  validator=ROOT/"scripts/release/validation/validate_release_evidence.py"
  verify=[sys.executable,str(validator),str(evidence_path),"1.2.3",*self.refs]
  checked=subprocess.run(verify,capture_output=True,text=True)
  self.assertEqual(checked.returncode,0,checked.stderr)
 def test_duplicate_or_misordered_image_components_rejected(self):
  invalid=[self.refs[0],self.refs[0],self.refs[2],self.refs[3]]
  with self.assertRaisesRegex(ValueError,"exactly backend, admin, widget, pg18"):B.build(self.path,"1.2.3",invalid,self.root/"bad")
  invalid=[self.refs[1],self.refs[0],self.refs[2],self.refs[3]]
  with self.assertRaisesRegex(ValueError,"exactly backend, admin, widget, pg18"):B.build(self.path,"1.2.3",invalid,self.root/"bad")
 def test_duplicate_attachment_paths_rejected(self):
  other=next(k for k in B.V.OBLIGATIONS if k!="website_filing")
  self.data["reviews"][other]={"status":"READY","basis":"same attachment fixture","responsible_party":"test-owner","verified_on":"2026-12-05","review_due_on":"2027-12-05","material_valid_until":None,"evidence_path":"attachments/review.pdf","evidence_sha256":hashlib.sha256(b"reviewed").hexdigest()}
  self.path.write_text(json.dumps(self.data))
  with self.assertRaisesRegex(ValueError,"duplicate evidence attachment path"):B.build(self.path,"1.2.3",self.refs,self.root/"bad")
 def test_symlink_parent_directory_rejected(self):
  original=self.root/"attachments/review.pdf";original.unlink()
  target=self.root/"real-attachments";target.mkdir();(target/"review.pdf").write_bytes(b"reviewed")
  (self.root/"attachments").rmdir();(self.root/"attachments").symlink_to(target,target_is_directory=True)
  self.data["reviews"]["website_filing"]["evidence_sha256"]=hashlib.sha256(b"reviewed").hexdigest();self.path.write_text(json.dumps(self.data))
  with self.assertRaisesRegex(ValueError,"symlink attachments"):B.build(self.path,"1.2.3",self.refs,self.root/"bad")
 def test_pending_fails_closed(self):
  self.data["reviews"]["website_filing"]["status"]="PENDING";self.path.write_text(json.dumps(self.data))
  with self.assertRaisesRegex(ValueError,"release evidence blocked"):B.build(self.path,"1.2.3",self.refs,self.root/"bad")
 def test_bad_attachment_hash_fails_closed(self):
  self.data["reviews"]["website_filing"]["evidence_sha256"]="0"*64;self.path.write_text(json.dumps(self.data))
  with self.assertRaisesRegex(ValueError,"release evidence blocked"):B.build(self.path,"1.2.3",self.refs,self.root/"bad")
 def test_symlink_rejected(self):
  a=self.root/"attachments/review.pdf";a.unlink();o=self.root/"inside-target.pdf";o.write_bytes(b"reviewed");a.symlink_to(o)
  with self.assertRaisesRegex(ValueError,"symlink"):B.build(self.path,"1.2.3",self.refs,self.root/"bad")
 def test_output_cannot_overwrite_evidence_json(self):
  before=self.path.read_bytes()
  with self.assertRaisesRegex(ValueError,"must not overwrite evidence inputs"):B.build(self.path,"1.2.3",self.refs,self.path)
  self.assertEqual(self.path.read_bytes(),before)
 def test_output_cannot_overwrite_attachment(self):
  attachment=self.root/"attachments/review.pdf";before=attachment.read_bytes()
  with self.assertRaisesRegex(ValueError,"must not overwrite evidence inputs"):B.build(self.path,"1.2.3",self.refs,attachment)
  self.assertEqual(attachment.read_bytes(),before)
 def test_output_symlink_is_rejected(self):
  target=self.root/"existing-target";target.write_bytes(b"keep")
  link=self.root/"output-link";link.symlink_to(target)
  with self.assertRaisesRegex(ValueError,"must not be a symlink"):B.build(self.path,"1.2.3",self.refs,link)
  self.assertEqual(target.read_bytes(),b"keep")
 def test_existing_output_is_not_overwritten(self):
  output=self.root/"existing.tar.gz";output.write_bytes(b"keep")
  with self.assertRaisesRegex(ValueError,"already exists"):B.build(self.path,"1.2.3",self.refs,output)
  self.assertEqual(output.read_bytes(),b"keep")
 def test_reproducible(self):
  x=self.root/"a";y=self.root/"b";B.build(self.path,"1.2.3",self.refs,x);B.build(self.path,"1.2.3",self.refs,y);self.assertEqual(x.read_bytes(),y.read_bytes())
if __name__=="__main__":unittest.main(verbosity=2)
