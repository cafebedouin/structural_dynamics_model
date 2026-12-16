import sys,json
sys.path.insert(0,"python")
from run_pipeline import classify_corpus
for cp,out,m in [("testsets","oq317.testsets.json",None),("testsets_haiku","oq317.haiku.json","claude-haiku-4-5"),("archives/datasets/kernel_v1","oq317.kernel_v1.json",None)]:
    try: r=classify_corpus(cp,out,m); print(cp,"OK",r["n_constraints"],flush=True)
    except Exception as e: print(cp,"FAIL",str(e)[:400],flush=True)
