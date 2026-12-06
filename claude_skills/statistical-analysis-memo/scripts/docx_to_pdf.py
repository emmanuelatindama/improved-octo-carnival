# Export .docx -> .pdf with Word COM (Windows). Usage: py docx_to_pdf.py <in.docx> <out.pdf>
# Kills stray WINWORD processes first: an open Word instance keeps the .docx locked and the next build fails with PermissionError.
import sys, os, time, subprocess
import win32com.client
subprocess.run(["taskkill", "/IM", "WINWORD.EXE", "/F"], capture_output=True); time.sleep(1)
src, dst = os.path.abspath(sys.argv[1]), os.path.abspath(sys.argv[2])
word = win32com.client.DispatchEx("Word.Application"); word.Visible = False; word.DisplayAlerts = 0
doc = word.Documents.Open(src, ReadOnly=True)
try: doc.Fields.Update()
except Exception as e: print("fields update:", e)
doc.ExportAsFixedFormat(dst, 17)          # 17 = wdExportFormatPDF
try: doc.Close(False); word.Quit()        # Word sometimes disconnects here; the PDF is already written
except Exception as e: print("close:", e)
print("PDF", dst)
