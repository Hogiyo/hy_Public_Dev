import tkinter as tk
from tkinter import filedialog, messagebox, Toplevel, Checkbutton, IntVar
import os
import win32com.client as win32

def check_if_excel_file_open(excel_file):
    try:
        excel = win32.GetActiveObject("Excel.Application")
        for wb in excel.Workbooks:
            if wb.FullName == os.path.abspath(excel_file):
                return True
    except Exception:
        pass
    return False

def excel_sheets_to_csvs(excel_file, output_dir, excel_base_name, status_label, selected_sheets):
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
        for sheet in wb.Worksheets:
            if selected_sheets.get(sheet.Name, False):
                csv_file_name = f"{excel_base_name}_{sheet.Name}.csv"
                csv_file_path = os.path.join(output_dir, csv_file_name)
                sheet.SaveAs(os.path.abspath(csv_file_path), FileFormat=6)  # FileFormat=6 is for CSV

        wb.Close(SaveChanges=False)
        os.startfile(output_dir)
        status_label.config(text="작업 완료!")
    except Exception as e:
        messagebox.showerror("에러", f"작업 중 오류가 발생했습니다.\n{e}")
        status_label.config(text="작업 실패")
    finally:
        if app_opened:
            excel.Quit()

def show_sheet_selection(excel_file, output_dir, excel_base_name, status_label):
    excel = win32.Dispatch("Excel.Application")
    wb = excel.Workbooks.Open(os.path.abspath(excel_file), ReadOnly=True)

    sheet_selection_window = Toplevel(root)
    sheet_selection_window.title("시트 선별!")
    
    selected_sheets = {}
    checkboxes = {}

    def select_all():
        for sheet_name in checkboxes:
            checkboxes[sheet_name].set(1)

    def deselect_all():
        for sheet_name in checkboxes:
            checkboxes[sheet_name].set(0)

    select_all_button = tk.Button(sheet_selection_window, text="전체 선택", command=select_all)
    select_all_button.pack(pady=5)
    
    deselect_all_button = tk.Button(sheet_selection_window, text="전체 선택 해제", command=deselect_all)
    deselect_all_button.pack(pady=5)

    for sheet in wb.Worksheets:
        selected_sheets[sheet.Name] = IntVar(value=1)
        checkboxes[sheet.Name] = selected_sheets[sheet.Name]
        check = Checkbutton(sheet_selection_window, text=sheet.Name, variable=selected_sheets[sheet.Name])
        check.pack(anchor="w")

    def process_selected_sheets():
        selected_sheets_bool = {name: var.get() == 1 for name, var in selected_sheets.items()}
        excel_sheets_to_csvs(excel_file, output_dir, excel_base_name, status_label, selected_sheets_bool)
        sheet_selection_window.destroy()

    confirm_button = tk.Button(sheet_selection_window, text="확인", command=process_selected_sheets)
    confirm_button.pack(pady=10)

    wb.Close(SaveChanges=False)

def process_file(option, status_label):
    file_path = filedialog.askopenfilename()
    if not file_path:
        return

    if check_if_excel_file_open(file_path):
        messagebox.showwarning("경고", "선택한 엑셀 파일이 이미 열려 있습니다.\n파일을 닫고 다시 시도해주세요.")
        return
    
    excel_base_name = os.path.splitext(os.path.basename(file_path))[0]
    
    output_dir = filedialog.askdirectory()
    if output_dir:
        show_sheet_selection(file_path, output_dir, excel_base_name, status_label)

def on_option_selected():
    status_label.config(text="작업 대기 중...")
    process_file(None, status_label)

# 메인 윈도우 생성
root = tk.Tk()
root.title("엑셀 시트를 CSV로 저장하기")
root.geometry("300x200")

# 상태 표시 레이블
status_label = tk.Label(root, text="작업 대기 중...")
status_label.pack(pady=10)

# 실행 버튼
execute_button = tk.Button(root, text="실행", command=on_option_selected)
execute_button.pack(pady=10)

root.mainloop()