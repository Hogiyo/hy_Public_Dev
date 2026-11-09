import random
from datetime import datetime

def SortMenubyOption(data,weekday_kw,dilivary_kw,hoesik_kw,dignity_kw):
    if weekday_kw:
        filtered_data=[]
        if weekday_kw=="T":
            for yoso in data:
                if yoso[1]:
                   filtered_data.append(yoso)
        else:
            for yoso in data:
                if yoso[2]:
                   filtered_data.append(yoso)
        data=filtered_data
    
    if dilivary_kw:
        filtered_data=[]
        if dilivary_kw=="N":
            for yoso in data:
                if (not yoso[3]):
                    filtered_data.append(yoso)
        else:
            for yoso in data:
                if yoso[3]:
                    filtered_data.append(yoso)
        data=filtered_data

    if hoesik_kw:
        filtered_data=[]
        for yoso in data:
            if yoso[4]:
                filtered_data.append(yoso)
        data=filtered_data

    if dignity_kw:
        filtered_data=[]
        for yoso in data:
            if yoso[-2]:
                filtered_data.append(yoso)
        data=filtered_data

    res=[]
    for yoso in data:
        for _ in range(yoso[-1]):
            res.append(yoso[0])
    return res

# [메뉴,토요일운영여부,일요일운영여부,배달여부,회식장소적합여부,분류,품위,선호도]
with open('./회사일대식당데이터.csv','r') as f:
    fdata=list(f)
data=[]
for yoso in fdata:
    yoso=yoso.strip().split(',')
    yoso[1]=bool(int(yoso[1]))
    yoso[2]=bool(int(yoso[2]))
    yoso[3]=bool(int(yoso[3]))
    yoso[4]=bool(int(yoso[4]))
    yoso[-2]=bool(int(yoso[-2]))
    yoso[-1]=int(yoso[-1])
    data.append(yoso)
#print(data)
today = datetime.today()
weekday_number = today.weekday()

kw=False
while (not kw):
    kw=input("필터를 거시겠습니까?[예(Y)/아니오(N)]:").upper()
    if kw=="Y":
        weekday_kw=False
        while (not weekday_kw):
            weekday_kw=input("[평일(P)/토요일(T)/일요일(I)]:").upper()
            if (not ((weekday_kw=="P") or (weekday_kw=="T") or (weekday_kw=="I"))):
                print("옵션에 없는 키입니다.")
                weekday_kw=False
        if weekday_kw=="P":
            weekday_kw=False
        
        dilivary_kw=False
        while (not dilivary_kw):
            dilivary_kw=input("배달시킬건가요?[무관(A)/예(Y)/아니오(N)]:").upper()
            if (not ((dilivary_kw=="A") or (dilivary_kw=="Y") or (dilivary_kw=="N"))):
                print("옵션에 없는 키입니다.")
                dilivary_kw=False
        if dilivary_kw=="A":
            dilivary_kw=False

        hoesik_kw=False
        while (not hoesik_kw):
            hoesik_kw=input("회식인가요?[예(Y)/아니오(N)]:").upper()
            if (not ((hoesik_kw=="Y") or (hoesik_kw=="N"))):
                print("옵션에 없는 키입니다.")
                hoesik_kw=False
        if hoesik_kw=="Y":
            hoesik_kw=True
        else:
            hoesik_kw=False

        dignity_kw=False
        while (not dignity_kw):
            dignity_kw=input("품위있는 자리인가요?[예(Y)/아니오(N)]:").upper()
            if (not ((dignity_kw=="Y") or (dignity_kw=="N"))):
                print("옵션에 없는 키입니다.")
                dignity_kw=False
        if dignity_kw=="Y":
            dignity_kw=True
        else:
            dignity_kw=False
        
        mokrok=SortMenubyOption(data,weekday_kw,dilivary_kw,hoesik_kw,dignity_kw)

    elif kw=="N":
        if weekday_number<5:
            mokrok=SortMenubyOption(data,False,False,False,False)
        elif weekday_number==5:
            mokrok=SortMenubyOption(data,"T",False,False,False)
        else:
            mokrok=SortMenubyOption(data,"I",False,False,False)
    elif kw==None:
        if weekday_number<5:
            mokrok=SortMenubyOption(data,False,False,False,False)
        elif weekday_number==5:
            mokrok=SortMenubyOption(data,"T",False,False,False)
        else:
            mokrok=SortMenubyOption(data,"I",False,False,False)
    else:
        print("옵션에 없는 키입니다.")
        kw=False
#print("-------------------------------------------")
#print(mokrok)
kw=True
while kw:
    kw=input(f"'{random.choice(mokrok)}'어떠신가요?[종료(Q)]:").upper()
    if kw=="Q":
        kw=False
    else:
        kw=True
