import os
import tkinter as tk
from tkinter import filedialog, messagebox
from PIL import Image
from io import BytesIO

if __name__ == "__main__":
    from multiprocessing import freeze_support
    freeze_support()

# 파일 크기를 지정된 크기(KB)로 줄이는 함수
def compress_image(file_path, target_size_kb):
    with Image.open(file_path) as img:
        img_format = img.format
        
        # 이미지를 바이트로 변환하여 크기 확인
        img_bytes = BytesIO()
        img.save(img_bytes, format=img_format)
        img_size_kb = len(img_bytes.getvalue()) / 1024
        
        # 이미지 품질을 점진적으로 낮춰 목표 용량에 도달할 때까지 반복
        quality = 95
        while img_size_kb > target_size_kb and quality > 5:
            img_bytes = BytesIO()
            img.save(img_bytes, format=img_format, quality=quality)
            img_size_kb = len(img_bytes.getvalue()) / 1024
            quality -= 5
        
        # 용량이 목표치보다 여전히 크다면 메타데이터 제거 및 리사이즈
        if img_size_kb > target_size_kb:
            # 메타데이터 제거 (EXIF 제거)
            img = Image.open(file_path)
            data = list(img.getdata())
            img_no_metadata = Image.new(img.mode, img.size)
            img_no_metadata.putdata(data)
            img_size_kb = len(img_bytes.getvalue()) / 1024
            
        if img_size_kb > target_size_kb:
            # 이미지 리사이즈 (90%씩 크기 줄이기)
            resize_ratio = 0.9
            while img_size_kb > target_size_kb and img.width > 100 and img.height > 100:
                new_width = int(img_no_metadata.width * resize_ratio)
                new_height = int(img_no_metadata.height * resize_ratio)
                img_no_metadata = img_no_metadata.resize((new_width, new_height))

                # 다시 이미지 크기를 확인
                img_bytes = BytesIO()
                img_no_metadata.save(img_bytes, format=img_format, quality=quality)
                img_size_kb = len(img_bytes.getvalue()) / 1024
                resize_ratio -= 0.1  # 점진적으로 더 줄이기
                
        # 최종 이미지를 저장
        output_path = os.path.splitext(file_path)[0] + f'_{target_size_kb}KB.{img_format.lower()}'
        with open(output_path, 'wb') as f:
            f.write(img_bytes.getvalue())
        
        return output_path

# 파일 선택 창을 사용하는 GUI 생성
def create_gui():
    root = tk.Tk()
    root.title("저질이미지만들기")
    
    label = tk.Label(root, text="이미지 파일을 선택하세요\n(여러개 선택가능)", width=40, height=10, bg="lightgrey")
    label.pack(pady=20)

    # 파일을 선택하는 함수
    def select_files():
        file_paths = filedialog.askopenfilenames(filetypes=[("Image files", "*.jpg *.jpeg *.png *.gif")])
        if not file_paths:
            return  # 파일을 선택하지 않으면 함수 종료
        
        target_size = target_size_entry.get()
        try:
            target_size_kb = int(target_size)
            if target_size_kb < 1 or target_size_kb > 10000:
                raise ValueError
        except ValueError:
            messagebox.showerror("Error", "1~10000 KB 사이에서 입력해주세요.")
            return
        
        # 여러 파일에 대해 이미지 압축 실행
        compressed_files = []
        for file_path in file_paths:
            compressed_file = compress_image(file_path, target_size_kb)
            compressed_files.append(compressed_file)
        
        # 압축된 파일들의 리스트를 보여줌
        messagebox.showinfo("Success", f"압축된 이미지 저장 완료:\n" + "\n".join(compressed_files))
    
    # 파일 선택 버튼
    select_button = tk.Button(root, text="파일 선택", command=select_files)
    select_button.pack(pady=10)

    # 용량 입력 필드
    target_size_label = tk.Label(root, text="어디까지 줄여드릴깝쇼? (KB):")
    target_size_label.pack(pady=10)
    
    target_size_entry = tk.Entry(root)
    target_size_entry.pack(pady=10)
    target_size_entry.insert(0, "40")  # 기본값 설정

    root.mainloop()

if __name__ == "__main__":
    create_gui()