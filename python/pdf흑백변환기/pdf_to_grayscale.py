import fitz  # PyMuPDF
from reportlab.pdfgen import canvas
from reportlab.lib.pagesizes import letter
import io

def convert_to_grayscale(input_path, output_path):
    # Open the original PDF
    document = fitz.open(input_path)
    grayscale_document = fitz.open()  # New PDF for grayscale pages

    for page_num in range(len(document)):
        page = document.load_page(page_num)
        pix = page.get_pixmap(colorspace=fitz.csGRAY)
        img_buffer = pix.tobytes("png")

        # Create a one-page PDF with the grayscale image
        packet = io.BytesIO()
        can = canvas.Canvas(packet, pagesize=letter)
        can.drawImage(io.BytesIO(img_buffer), 0, 0, width=letter[0], height=letter[1])
        can.save()

        # Add the grayscale page to the new PDF
        packet.seek(0)
        grayscale_page = fitz.open("pdf", packet.read())
        grayscale_document.insert_pdf(grayscale_page)

    grayscale_document.save(output_path)
    document.close()
    grayscale_document.close()

if __name__ == "__main__":
    import sys
    if len(sys.argv) != 3:
        print("Usage: pdf_to_grayscale <input_pdf> <output_pdf>")
    else:
        input_pdf = sys.argv[1]
        output_pdf = sys.argv[2]
        convert_to_grayscale(input_pdf, output_pdf)