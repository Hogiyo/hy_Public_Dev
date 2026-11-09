import tkinter as tk
from tkinter import filedialog, messagebox
import fitz  # PyMuPDF
import os

def select_pdfs():
    file_paths = filedialog.askopenfilenames(title="Select PDF Files", filetypes=[("PDF files", "*.pdf")])
    if file_paths:
        file_listbox.delete(0, tk.END)
        for path in file_paths:
            file_listbox.insert(tk.END, path)

def extract_images():
    output_format = format_var.get()
    if output_format not in ["jpg", "png"]:
        messagebox.showerror("Error", "Please select an output format.")
        return

    pdf_paths = file_listbox.get(0, tk.END)
    if not pdf_paths:
        messagebox.showerror("Error", "Please select PDF files.")
        return

    output_dir = filedialog.askdirectory(title="Select Output Directory")
    if not output_dir:
        return

    for pdf_path in pdf_paths:
        try:
            doc = fitz.open(pdf_path)
            base_name = os.path.splitext(os.path.basename(pdf_path))[0]
            for i, page in enumerate(doc):
                pix = page.get_pixmap()
                output_path = os.path.join(output_dir, f"{base_name}_page_{i+1}.{output_format}")
                if output_format == "png":
                    pix.save(output_path, format="PNG")
                else:
                    pix.save(output_path, format="JPEG")
            messagebox.showinfo("Success", f"Images extracted successfully from {os.path.basename(pdf_path)}")
        except Exception as e:
            messagebox.showerror("Error", f"Failed to extract images from {pdf_path}: {str(e)}")

app = tk.Tk()
app.title("PDF to Image Extractor")

format_var = tk.StringVar(value="jpg")

frame = tk.Frame(app)
frame.pack(pady=10)

select_button = tk.Button(frame, text="Select PDFs", command=select_pdfs)
select_button.grid(row=0, column=0, padx=5)

file_listbox = tk.Listbox(frame, selectmode=tk.MULTIPLE, width=50, height=10)
file_listbox.grid(row=1, column=0, columnspan=2, pady=10)

output_format_frame = tk.Frame(frame)
output_format_frame.grid(row=2, column=0, columnspan=2, pady=5)

jpg_radio = tk.Radiobutton(output_format_frame, text="JPG", variable=format_var, value="jpg")
jpg_radio.pack(side=tk.LEFT, padx=5)

png_radio = tk.Radiobutton(output_format_frame, text="Transparent PNG", variable=format_var, value="png")
png_radio.pack(side=tk.LEFT, padx=5)

extract_button = tk.Button(frame, text="Extract Images", command=extract_images)
extract_button.grid(row=3, column=0, columnspan=2, pady=10)

app.mainloop()