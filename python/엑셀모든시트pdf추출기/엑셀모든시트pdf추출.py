import tkinter as tk
from tkinter import filedialog, messagebox
import os
import win32com.client as win32

def check_if_excel_file_open(excel_file):
    try:
        # 이미 Excel이 열려있는지 확인
        excel = win32.GetActiveObject("Excel.Application")
        for wb in excel.Workbooks:
            if wb.FullName == os.path.abspath(excel_file):
                return True  # 파일이 이미 열려 있음
    except Exception:
        pass
    return False

def excel_to_pdf(excel_file, pdf_file, status_label):
    excel = None
    app_opened = False

    try:
        excel = win32.Dispatch("Excel.Application")
        excel.Visible = False
        app_opened = True
    except:
        messagebox.showerror("에러", "Excel을 시작할 수 없습니다.")
        return

    status_label.config(text="작업 진행 중...")

    try:
        wb = excel.Workbooks.Open(os.path.abspath(excel_file), ReadOnly=True)
        wb.ExportAsFixedFormat(0, os.path.abspath(pdf_file))
        wb.Close(SaveChanges=False)
        output_dir = os.path.dirname(pdf_file)
        os.startfile(output_dir)
        status_label.config(text="작업 완료!")
    except Exception as e:
        messagebox.showerror("에러", f"작업 중 오류가 발생했습니다.\n{e}")
        status_label.config(text="작업 실패")
    finally:
        if app_opened:
            excel.Quit()

def excel_sheets_to_pdfs(excel_file, output_dir, excel_base_name, status_label):
    excel = None
    app_opened = False

    try:
        excel = win32.Dispatch("Excel.Application")
        excel.Visible = False
        app_opened = True
    except:
        messagebox.showerror("에러", "Excel을 시작할 수 없습니다.")
        return

    status_label.config(text="작업 진행 중...")

    try:
        wb = excel.Workbooks.Open(os.path.abspath(excel_file), ReadOnly=True)
        sheet_count = len(wb.Worksheets) 
        for index, sheet in enumerate(wb.Worksheets, start=1):
            sheet_name = sheet.Name
            pdf_file_name = f"{excel_base_name}_{index}_{sheet_name}.pdf"
            pdf_file_path = os.path.join(output_dir, pdf_file_name)

            sheet.ExportAsFixedFormat(0, os.path.abspath(pdf_file_path))

        wb.Close(SaveChanges=False)
        os.startfile(output_dir)
        status_label.config(text="작업 완료!")
    except Exception as e:
        messagebox.showerror("에러", f"작업 중 오류가 발생했습니다.\n{e}\nlen:{sheet_count}")
        status_label.config(text="에러메세지를 확인해주세요")
    finally:
        if app_opened:
            excel.Quit()

def process_file(option, status_label):
    file_path = filedialog.askopenfilename()
    if not file_path:
        return
    
    # 파일이 열려 있는지 확인
    if check_if_excel_file_open(file_path):
        messagebox.showwarning("경고", "선택한 엑셀 파일이 이미 열려 있습니다.\n파일을 닫고 다시 시도해주세요.")
        return
    
    excel_base_name = os.path.splitext(os.path.basename(file_path))[0]
    
    if option == "1":
        output_pdf = filedialog.asksaveasfilename(defaultextension=".pdf", 
                                                  filetypes=[("PDF files", "*.pdf")],
                                                  initialfile=f"{excel_base_name}.pdf")
        if output_pdf:
            excel_to_pdf(file_path, output_pdf, status_label)
    elif option == "2":
        output_dir = filedialog.askdirectory()
        if output_dir:
            excel_sheets_to_pdfs(file_path, output_dir, excel_base_name, status_label)

def on_option_selected():
    selected_option = option_var.get()
    status_label.config(text="작업 대기 중...")
    process_file(selected_option, status_label)

# 메인 윈도우 생성
root = tk.Tk()
root.title("엑셀모든시트pdf추출기")
root.geometry("300x200")

option_var = tk.StringVar(value="1")

# 옵션1 라디오 버튼
option1_rb = tk.Radiobutton(root, text="전체를 한 파일로", variable=option_var, value="1")
option1_rb.pack(anchor="w", padx=20, pady=5)

# 옵션2 라디오 버튼
option2_rb = tk.Radiobutton(root, text="각 시트별 한 파일로", variable=option_var, value="2")
option2_rb.pack(anchor="w", padx=20, pady=5)

# 상태 표시 레이블
status_label = tk.Label(root, text="작업 대기 중...")
status_label.pack(pady=10)

# 실행 버튼
execute_button = tk.Button(root, text="실행", command=on_option_selected)
execute_button.pack(pady=10)

root.mainloop()