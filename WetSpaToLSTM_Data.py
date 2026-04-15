import time
##############################################
# 输入1：从相对路径读取sid "PathSaveProject_B.txt" 和计算时间days "PathSaveProject_day.txt"
# 输入2：ST_Solution计算起始与结束时间；运行前删除
        # "delete ST_LSTM_input where sid =   and tm > StartTime and tm < EndTime;
# 输入3：ST_LSTM_Info
# 输入4：ST_runoff
# 输入5：ST_lstm_output-----获得历史用水信息
# 输出：ST_LSTM_input表，生成每个取用水户的ss和历史3天用水信息
##############################################
import numpy as np
import pymssql
from datetime import datetime,timedelta
import datetime

connect0 = pymssql.connect(host='localhost',server='**',port='***',user='',
                          password='**',database='**') #

# 相对路径读取水文模型的方案名
with open("PathSaveProject_B.txt", "r") as f:
    data = f.readline()
sid = str(data.strip('\n'))
# 相对路径读取水文模型运行天数，计算时间
with open("PathSaveProject_day.txt", "r") as f1:
    data_day = f1.readline()
days = int(data_day.strip('\n'))

# 读取计算起始日期
db00 = connect0.cursor()  # 创建游标对象
queryStart00: str = "select IYEARW from ST_Solution where sid = " + sid + ";"
db00.execute(queryStart00)
##获得计算起始日期
data00: object = db00.fetchall()
# 读取计算结束日期
db001 = connect0.cursor()  # 创建游标对象
queryStart001: str = "select IYEARE from ST_Solution where sid = " + sid + ";"
db001.execute(queryStart001)
##获得计算结束日期
data001: object = db00.fetchall()
StartTime = data00[0]
StartTime_str = StartTime[0].strftime('%Y-%m-%d') + " 08:00:00.000"
EndTime = data001[0]
EndTime_str = EndTime[0].strftime('%Y-%m-%d') + " 08:00:00.000"

nowTime = StartTime[0] + timedelta(days=days)
nowTime_str = nowTime.strftime('%Y-%m-%d') + " 08:00:00.000"
hisTime1 = StartTime[0] + timedelta(days=days-1)
hisTime2 = StartTime[0] + timedelta(days=days-2)
hisTime3 = StartTime[0] + timedelta(days=days-3)

historyTime1_str = hisTime1.strftime('%Y-%m-%d') + " 08:00:00.000"
historyTime2_str = hisTime2.strftime('%Y-%m-%d') + " 08:00:00.000"
historyTime3_str = hisTime3.strftime('%Y-%m-%d') + " 08:00:00.000"

# 读取取用水户和子流域对应信息表
db0 = connect0.cursor()  # 创建游标对象
queryStart0: str = "select iwiu,reachID from ST_LSTM_Info order by iwiu"
db0.execute(queryStart0)
#获得结果list，每个元素是一个元组
SubRelWiu = db0.fetchall()
# 转换为字典
dic_SubRelWiu = dict(SubRelWiu)

db00 = connect0.cursor()  # 创建游标对象
queryStart00: str = "select iwiu,wateruse_med from ST_InitStateWaterUse order by iwiu;"
db00.execute(queryStart00)
rows00 = db00.fetchall()
wateruse_med = dict(rows00)

db50 = connect0.cursor()  # 创建游标对象
sql0 = "delete ST_LSTM_input where sid = " + str(sid) + " and tm > '" + StartTime_str + "' and tm <'" + EndTime_str + "';"
db50.execute(sql0)  # 执行sql语句
connect0.commit()  # 提交

for i,j in SubRelWiu:
    # 读取取用水户iwiu
    db1 = connect0.cursor()  # 创建游标对象
    queryStart1: str = "select ss from ST_runoff where sid =" + sid + "  and reachid = " + str(j) + " and tm = '" + nowTime_str +  "' ;"
    db1.execute(queryStart1)
    rows1 = db1.fetchall()
    data_sm = np.array(rows1)

    db2 = connect0.cursor()  # 创建游标对象
    queryStart2: str = "select day_w from ST_lstm_output where sid =" + sid + "  and iwiu = " + str(i)  + " and tm = '" + historyTime1_str + "' ;"
    db2.execute(queryStart2)
    rows2 = db2.fetchall()
    if(len(rows2) !=0):
        data_his1 = np.array(rows2)
    else:
        # data_his1 = wateruse_med.get(i,-9999)
        data_his1 = 0

    db3 = connect0.cursor()  # 创建游标对象
    queryStart3: str = "select day_w from ST_lstm_output where sid =" + sid + "  and iwiu = " + str(i)  + " and tm = '" + historyTime2_str + "' ;"
    db3.execute(queryStart3)
    rows3 = db3.fetchall()
    if (len(rows3) != 0):
        data_his2 = np.array(rows3)
    else:
        # data_his2 = wateruse_med.get(i, -9999)
        data_his2 = 0

    db4 = connect0.cursor()  # 创建游标对象
    queryStart4: str = "select day_w from ST_lstm_output where sid =" + sid + "  and iwiu = " + str(i)  + " and tm = '" + historyTime3_str + "' ;"
    db4.execute(queryStart4)
    rows4 = db4.fetchall()
    if (len(rows4) != 0):
        data_his3 = np.array(rows4)
    else:
        # data_his3 = wateruse_med.get(i, -9999)
        data_his3 = 0


    db5 = connect0.cursor()  # 创建游标对象
    sql = "INSERT INTO ST_LSTM_input (sid, iwiu, tm, ss, history1, history2, history3) VALUES( " \
          + str(sid) + "," + str(i) + ",'" + nowTime_str + "'," + str(data_sm[0,0]) \
          + "," + str(data_his1)  + "," + str(data_his2) + "," + str(data_his3) + ")"
    db5.execute(sql)  # 执行sql语句
    connect0.commit()  # 提交


