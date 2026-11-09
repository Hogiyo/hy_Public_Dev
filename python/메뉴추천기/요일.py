from datetime import datetime

# 오늘 날짜 가져오기
today = datetime.today()

# 요일을 숫자로 가져오기 (월요일=0, 일요일=6)
weekday_number = today.weekday()

# 요일을 문자열로 변환
weekdays = ['월요일', '화요일', '수요일', '목요일', '금요일', '토요일', '일요일']
weekday_str = weekdays[weekday_number]

print(f"오늘은 {weekday_str}입니다.")