import tkinter as tk
from tkinter import filedialog, messagebox
import os
from PIL import Image

def convert_webp_to_png(input_dir, output_dir, status_label):
    status_label.config(text="작업 진행 중...")
    
    try:
        if not os.path.exists(output_dir):
            os.makedirs(output_dir)

        files_converted = 0
        for file_name in os.listdir(input_dir):
            if file_name.lower().endswith(".webp"):
                input_path = os.path.join(input_dir, file_name)
                output_file_name = os.path.splitext(file_name)[0] + ".png"
                output_path = os.path.join(output_dir, output_file_name)

                with Image.open(input_path) as img:
                    img.save(output_path, "PNG")
                    files_converted += 1

        if files_converted > 0:
            status_label.config(text=f"변환 완료! 총 {files_converted}개의 파일을 변환했습니다.")
            os.startfile(output_dir)
        else:
            status_label.config(text="변환할 .webp 파일이 없습니다.")

    except Exception as e:
        messagebox.showerror("에러", f"작업 중 오류가 발생했습니다.\n{e}")
        status_label.config(text="작업 실패")

def on_start_conversion():
    input_dir = filedialog.askdirectory(title=".webp 파일이 있는 폴더 선택")
    if not input_dir:
        return

    output_dir = filedialog.askdirectory(title="저장할 폴더 선택")
    if not output_dir:
        return

    convert_webp_to_png(input_dir, output_dir, status_label)

# 메인 윈도우 생성
root = tk.Tk()
root.title("WEBP to PNG 변환기")
root.geometry("300x150")

# 상태 표시 레이블
status_label = tk.Label(root, text="작업 대기 중...")
status_label.pack(pady=10)

# 실행 버튼
execute_button = tk.Button(root, text="변환 시작", command=on_start_conversion)
execute_button.pack(pady=10)

root.mainloop()
