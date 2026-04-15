import numpy as np
import pandas as pd
import torch
import torch.utils.data as Data
import torch.nn as nn
import xlrd
from pandas import DataFrame
from sklearn.metrics import r2_score
import pymssql
import datetime
import timeit
import matplotlib.pyplot as plt
import os

def mkdir(path):
    folder = os.path.exists(path)

    if not folder:  # 判断是否存在文件夹如果不存在则创建为文件夹
        os.makedirs(path)  # makedirs 创建文件时如果路径不存在会创建这个路径
        print
        "---  new folder...  ---"
        print
        "---  OK  ---"

    else:
        print
        "---  There is this folder!  ---"


sid = "Sid1"
file = "E:\\WWdataset\\LSTM_Data\\Result\\" + sid
road = "E:\\WWdataset\\LSTM_Data\\Result\\" + sid + "\\"
# mkdir(file)  # 调用函数
# 数据库数据导出
connect = pymssql.connect(host='localhost',server='**',port='***',user='',
                          password='**',database='**') #
table_name = "result_lstm_data"
table_name2 = "Result_LSTM_reorganize"

for Amont_Tp in range(1,10):

    db3 = connect_R.cursor()  # 创建游标对象导入结果
    db4 = connect_R.cursor()  # 创建游标对象导入结果
    db5 = connect_R.cursor()  # 创建游标对象导入结果
    db6 = connect_R.cursor()  # 创建游标对象导入结果
    list = []

    data = xlrd.open_workbook(road + sid + '_' + "Tp" + str(Amont_Tp) + "预报序列.xlsx")
    table = data.sheet_by_name('rt_1')
    r_t=0
    list_values = []
    for x in range(1,table.nrows):
        values = []
        row = table.row_values(x)
        for i in range(1, 7):
            values.append(row[i])
        list_values.append(values)

    flow = pd.DataFrame(list_values)

    num = 0
    sidtosql = sid + '_' + "Tp" + str(Amont_Tp) + '_rt' + str(r_t + 1)
    sql0 = "delete " + table_name + " where sid = '" + sidtosql + "';"
    db4.execute(sql0)  # 执行sql语句
    connect_R.commit()  # 提交
    for i in range(len(list_values)):
        row_data = list_values[i]  # 按行获取值
        value = (row_data[0], row_data[1], row_data[2], row_data[3], row_data[4], row_data[5])
        list.append(value)  # 将数据暂存在列表
        sql = "INSERT INTO " + table_name + " (sid, iwiu, year, TRAD_TP, days, day_w_obs, day_w_sim) VALUES(" \
              + "'" + str(sidtosql) + "'," + str(row_data[0]) + "," + str(row_data[1]) + "," + str(row_data[2]) \
              + "," + str(row_data[3]) + "," + str(row_data[4]) + "," + str(row_data[5]) + ")"
        db3.execute(sql)  # 执行sql语句
        connect_R.commit()  # 提交

    sql1 = "delete " + table_name2 + " where sid = '" + sidtosql + "';"
    db5.execute(sql1)  # 执行sql语句
    connect_R.commit()  # 提交
    sql2 = "INSERT INTO " + table_name2 + " SELECT a.sid,a.IWIU-1,  b.WIU_CD, DATEADD(day, a.days, convert(datetime,convert(varchar(4),a.year) + '-01-01'))  DT, " \
                                          "a.DAY_W_OBS,a.DAY_W_SIM FROM [dbo].[Result_LSTM_Data] a left join [weiheww].[dbo].[st_wiuinfo] b on (a.iwiu = (b.iwiu+1)) " \
                                          " where a.sid = '" + str(sidtosql) + "'  ;"
    db6.execute(sql2)  # 执行sql语句
    connect_R.commit()  # 提交

    db3.close()  # 关闭游标
    db4.close()  # 关闭游标
    db5.close()  # 关闭游标
connect_R.close()  # 关闭连接