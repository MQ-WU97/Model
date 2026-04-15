import numpy as np
import pandas as pd
import torch
import torch.utils.data as Data
import torch.nn as nn
from pandas import DataFrame
from sklearn.metrics import r2_score
import pymssql
import datetime
import timeit
import matplotlib.pyplot as plt
import os
import FHV_FLV as FV


# 定义反向传播的Relu #
class Reluloss(nn.Module):
    __constants__ = ['reduction']

    def __init__(self):
        super(Reluloss, self).__init__()

    def forward(self, input, target):
        mmm = input - target
        return nn.functional.relu(mmm)


class CustomLoss(nn.Module):
    def __init__(self):
        super().__init__()

    def forward(self, x, y):
        # cos_loss = torch.mean(torch.pow((x - y), 2))
        z = torch.mean(y)
        # obs, sim = y.squeeze(), x.squeeze()
        # loss_flv = FV.FLV(obs, sim)
        # loss_r2 = 1 - torch.sum(torch.abs(x - y)) / torch.sum(torch.abs(y - z))
        # loss_lgnse = 1 - torch.sum(torch.pow((torch.log(y) - torch.log(x)), 2)) / torch.sum(torch.pow((torch.log(y) - torch.log(z)), 2))
        loss_nse = torch.sum(torch.pow((x - y), 2)) / torch.sum(torch.pow((y - z), 2)) - 1

        loss = loss_nse
        return loss


def nse(y, x):
    z = np.mean(y)
    result_nse = 1 - np.sum((x - y)**2) / np.sum((z - y)**2)
    return result_nse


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


# Hyper Parameter
EPOCHES = 600
LR = 0.0015

# BATCH_SIZE = 16
NUM_LAYERS = 2
HIDDEN_SIZE = 64
OUT_SIZE = 1

train_data_ratio = 0.7
test_data_ratio = 0.3
INPUT_SIZE = 6
TIME_STEP = 30
run_time = 1
sid = "Sid2_NoSml"
Description = " "

file = "E:\\WWdataset\\LSTM_Data\\Result\\" + sid
road = "E:\\WWdataset\\LSTM_Data\\Result\\" + sid + "\\"
mkdir(file)  # 调用函数

str1 = '2016-01-01'
date1 = datetime.datetime.strptime(str1[0:10], "%Y-%m-%d")
str2 = '2019-01-01'
date2 = datetime.datetime.strptime(str2[0:10], "%Y-%m-%d")
str3 = '2021-01-01'
date3 = datetime.datetime.strptime(str3[0:10], "%Y-%m-%d")

# Amont_Tp = range(1，10)
# for Amont_Tp in range(1,10):
Amont_Tp=2
S_time = timeit.default_timer()
#### Data Read ####
# 数据库数据导出
connect = pymssql.connect(host='localhost',server='**',port='***',user='',
                          password='**',database='**') #

db1 = connect.cursor()  # 创建游标对象
queryStart1: str = "select  sum(d.day_w),d.dt,year(d.dt),d.reachid, DATEDIFF(day,(str(year(d.dt)) + '-01-01'),d.dt)+1 AS DiffDate," \
                   "avg(d.p),avg(d.rh),avg(d.s),avg(d.t) from ST_join_Data_reach_percent d " \
                   + "where  d.day_w>0  and d.wutype>1  and d.dt >=\'" + str(date1) \
                   + "\' and d.dt < \'" + str(date2) + "\' group by d.reachid, d.dt order by d.reachid, d.dt"
db1.execute(queryStart1)
rowT = db1.fetchall()
db2 = connect.cursor()  # 创建游标对象
queryStart2: str = "select  sum(d.day_w),d.dt,year(d.dt),d.reachid, DATEDIFF(day,(str(year(d.dt)) + '-01-01'),d.dt)+1 AS DiffDate," \
                   "avg(d.p),avg(d.rh),avg(d.s),avg(d.t) from ST_join_Data_reach_percent d " \
                   + "where d.day_w>0 and d.wutype>1  and d.dt >=\'" + str(date2) \
                   + "\' and d.dt < \'" + str(date3) + "\'group by d.reachid, d.dt  order by d.reachid, d.dt"
db2.execute(queryStart2)
rowF = db2.fetchall()
dataT = np.array(rowT)
dataF = np.array(rowF)
data = np.vstack((dataT, dataF))
data0 = np.vstack((dataT, dataF))

Description = queryStart1 + "\n" + queryStart2

# data = pd.read_csv( road + "Input\\" + name + ".csv",
#                     usecols=['day_w','p','rh','s','t','ws','BsDem', 'gdp','soil','npp','pop','IRR_pert'])
# data = np.array(data)

total_len = data.shape[0]
BATCH_SIZE = int(total_len * 0.05)

############################### LSTM EXECUTE #########################
score = np.zeros(shape=[1, 2 * 3 + 1, run_time])  # LT, [NSE PCC AB FHV FLV epoch]*2, RT
optflow = np.zeros(shape=[total_len, run_time])

Y = data[TIME_STEP:, 0]  # target data
# split
real_len = Y.shape[0]
train_len = (dataT[TIME_STEP:, 0]).shape[0]


# scaling
def mmn(aa):
    a_max = aa.max()
    a_min = aa.min()
    aa = (aa - a_min) / (a_max - a_min)
    return aa


for j in range(3, INPUT_SIZE+3):                  #TORCH SHAPE
    data[:, j] = mmn(data[:, j])

Y_nor = mmn(Y)

# data stack
for i in range(total_len - TIME_STEP):
    if i == 0:
        x_cell = data[i:i + TIME_STEP, 3:]            #TORCH SHAPE
    else:
        his_data = data[i:i + TIME_STEP, 3:]       #TORCH SHAPE
        x_cell = np.r_[x_cell, his_data]

    print('stack：', i, ' // ', 'total:{:.4f}'.format(total_len - TIME_STEP), '\n')

# to float
x_cell = x_cell.astype(np.float32)
Y_nor = Y_nor.astype(np.float32)

# to tensor
X_ten = torch.from_numpy(x_cell.reshape(-1, TIME_STEP, INPUT_SIZE)).float()
Y_ten = torch.from_numpy(Y_nor.reshape(-1, OUT_SIZE)).float()

# test_len = int(total_len * test_data_ratio)
k_list = [0, train_len]

X_train = X_ten[:k_list[1], :, :]
Y_train = Y_ten[:k_list[1], :]
X_test = X_ten[k_list[1]:, :, :]
Y_test = Y_ten[k_list[1]:, :]

# unnor-  for evaluation
qmax = 1000
qmin = 0
Y_train_obs_unnor = np.array(Y_train) * (qmax - qmin) + qmin
Y_test_obs_unnor = np.array(Y_test) * (qmax - qmin) + qmin
# Y_train_obs_unnor = np.array(Y_train)
# Y_test_obs_unnor = np.array(Y_test)

Out_loss_train = np.zeros(shape=[1, EPOCHES])
Out_loss_test = np.zeros(shape=[1, EPOCHES])
train = DataFrame()
val = DataFrame()
# run
for r_t in range(run_time):

    net_name = road + "net_" + "Tp" + str(Amont_Tp) + "_rt" + str(r_t)
    R_test_opt = -100
    # data load
    train_dataset = Data.TensorDataset(X_train, Y_train)
    train_loader = torch.utils.data.DataLoader(dataset=train_dataset,
                                               batch_size=BATCH_SIZE,
                                               shuffle=True)
    test_dataset = Data.TensorDataset(X_test, Y_test)
    test_loader = torch.utils.data.DataLoader(dataset=test_dataset,
                                              batch_size=BATCH_SIZE,
                                              shuffle=True)


    # Network
    class inflow_net(nn.Module):
        def __init__(self):
            super(inflow_net, self).__init__()
            self.linear = nn.Linear(INPUT_SIZE, INPUT_SIZE)
            self.relu = nn.ReLU()
            self.lstm = nn.LSTM(input_size=INPUT_SIZE, hidden_size=HIDDEN_SIZE, num_layers=NUM_LAYERS,
                                dropout=0.05, batch_first=True)
            self.out = nn.Linear(HIDDEN_SIZE, OUT_SIZE)

        def forward(self, X):
            X = self.relu(self.linear(X))

            l_out, (h_n, h_c) = self.lstm(X, None)

            out = self.out(l_out[:, -1, :])
            return out


    net = inflow_net()

    optimizer = torch.optim.Adam(net.parameters(), lr=LR)
    # optimizer=torch.optim.SGD(net.parameters(), lr=LR,momentum= zero dampening,nesterov=True)

    # loss_func = nn.MSELoss()
    # loss_func = Reluloss()  # 自定义loss
    loss_func = CustomLoss()  # 自定义loss

    # train and evaluate
    for epoch in range(EPOCHES):

        start = timeit.default_timer()
        # 中间写代码块

        for i, (x, y) in enumerate(train_loader):
            outputs = net(x)
            loss = loss_func(outputs.view(-1, 1), y.view(-1, 1))
            optimizer.zero_grad()
            loss.backward()
            optimizer.step()
        for i1, (x1, y1) in enumerate(test_loader):
            outputs1 = net(x1)
            loss_test = loss_func(outputs1.view(-1, 1), y1.view(-1, 1))

        end = timeit.default_timer()
        time_run = end - start
        print('Epoch [{}/{}], Loss: {:.4f}, Loss_test: {:.4f},Running time: {:.4f} seconds'.format(epoch + 1, EPOCHES,
                                                                                                   loss.item(),
                                                                                                   loss_test.item(),
                                                                                                   time_run))
        Out_loss_train[0, epoch] = loss.item()
        Out_loss_test[0, epoch] = loss_test.item()
        with torch.no_grad():
            Y_test_pred_unnor_re = np.array(net(X_test)) * (qmax - qmin) + qmin
            # R_test_re = r2_score(Y_test_obs_unnor, Y_test_pred_unnor_re)
            R_test_re = np.corrcoef(Y_test_obs_unnor.squeeze(),Y_test_pred_unnor_re.squeeze())[0,1]

            if R_test_re > R_test_opt:
                torch.save(net.state_dict(), net_name)  # 保存训练结果函数
                Y_train_pred_unnor = np.array(net(X_train)) * (qmax - qmin) + qmin

                # R_train = r2_score(Y_train_obs_unnor, Y_train_pred_unnor)
                R_train = np.corrcoef(Y_train_obs_unnor.squeeze(),Y_train_pred_unnor.squeeze())[0,1]
                Y_test_pred_unnor = Y_test_pred_unnor_re
                R_test_opt = R_test_re
                epoch_opt = epoch

                print(r_t, '结果已更新\n', 'train:{:.4f}, test:{:.4f},epoch:{:.4f}'.format(
                    R_train, R_test_opt, epoch_opt), '\n')

    # correct <0 value
    Y_train_pred_unnor[Y_train_pred_unnor < 0] = 0
    Y_test_pred_unnor[Y_test_pred_unnor < 0] = 0

    # series*rt
    optflow[TIME_STEP:train_len + TIME_STEP, r_t] = Y_train_pred_unnor.squeeze()
    optflow[train_len + TIME_STEP:, r_t] = Y_test_pred_unnor.squeeze()

    # 指标计算   # LT, [NSE PCC AB RMSE MAE])*2+eopch, RT
    for pi in range(2):
        if pi == 0:
            obs, sim = Y_train_obs_unnor.squeeze(), Y_train_pred_unnor.squeeze()
        else:
            obs, sim = Y_test_obs_unnor.squeeze(), Y_test_pred_unnor.squeeze()
        score[0, 3 * pi + 0, r_t] = r2_score(obs, sim)  # r2
        # score[0, 4 * pi + 1, r_t] = nse(obs, sim)  # nse
        score[0, 3 * pi + 1, r_t] = np.corrcoef(obs, sim)[0, 1]  # PCC
        score[0, 3 * pi + 2, r_t] = abs((sim - obs).sum() / obs.sum())  # AB

    score[0, -1, r_t] = epoch_opt  # epoch

    print(r_t, 'Finished')
    print('train:{:.4f},test:{:.4f}, epoch:{}'.format(R_train, R_test_opt, epoch_opt))

    train[str(r_t)] = np.array(Out_loss_train[0, :])
    val[str(r_t)] = np.array(Out_loss_test[0, :])

    # plot train and validation loss
    plt.clf()
    plt.figure(figsize=(8, 8), dpi=200)
    plt.plot(train[str(r_t)], color='blue', label='train')
    plt.plot(val[str(r_t)], color='orange', label='validation')
    plt.title('model train vs validation loss')
    plt.ylabel('loss')
    plt.xlabel('epoch')
    plt.legend(['train', 'validation'], loc='upper right')
    plt.savefig(road + "Tp" + str(Amont_Tp) + 'rt' + str(r_t) + '.jpg')
    plt.show()

# 输出
if os.path.exists(road + sid + '_' + "Tp" + str(Amont_Tp) + "预报评分.xlsx"):
    os.remove(road + sid + '_' + "Tp" + str(Amont_Tp) + "预报评分.xlsx")
if os.path.exists(road + sid + '_' + "Tp" + str(Amont_Tp) + "预报序列.xlsx"):
    os.remove(road + sid + '_' + "Tp" + str(Amont_Tp) + "预报序列.xlsx")

with pd.ExcelWriter(road + sid + '_' + "Tp" + str(Amont_Tp) + "预报评分.xlsx") as writer:
    for r_t in range(run_time):
        pd.DataFrame(score[:, :, r_t]).to_excel(writer,
                                                header=[ 'NSE', 'PCC', 'AB', 'NSE', 'PCC', 'AB', 'epoch'],
                                                index=True, sheet_name='rt_' + str(r_t + 1))

table_name = "Result_LSTM_Data_reach"
table_name2 = "Result_LSTM_reorganize_reach"
db3 = connect_R.cursor()  # 创建游标对象导入结果
db4 = connect_R.cursor()  # 创建游标对象导入结果
db5 = connect_R.cursor()  # 创建游标对象导入结果
db6 = connect_R.cursor()  # 创建游标对象导入结果
list = []
with pd.ExcelWriter(road + sid + '_' + "Tp" + str(Amont_Tp) + "预报序列.xlsx") as writer:
    for r_t in range(run_time):
        output = np.c_[data0[:, 2].reshape(-1, 1),
                       data0[:, 1].reshape(-1, 1),
                       data0[:, 3].reshape(-1, 1),
                       data0[:, 0].reshape(-1, 1),
                       optflow[:, r_t].reshape(-1, 1)]
        flow = pd.DataFrame(output)
        flow.to_excel(writer, header=['Iwiu', 'year',  'DT', 'day_w_obs', 'day_w_sim'],
                      index=True, sheet_name='rt_' + str(r_t + 1))


db3.close()  # 关闭游标
db4.close()  # 关闭游标
db5.close()  # 关闭游标
connect_R.close()  # 关闭连接

E_time = timeit.default_timer()
f = open(road + "Tp" + str(Amont_Tp) + 'log.txt', 'w')
f.write('Sid: %s \n' % str(sid))
f.write('Description:\n %s \n' % str(Description))
f.write('Train period: %s to  ' % str(date1))
f.write(str(date2) + '\n')
f.write('Test period: %s to  ' % str(date2))
f.write(str(date3) + '\n')
f.write('EPOCHES: %s \n' % str(EPOCHES))
f.write('LR: %s \n' % str(LR))
f.write('BATCH_SIZE: %s \n' % str(BATCH_SIZE))
f.write('NUM_LAYERS: %s \n' % str(NUM_LAYERS))
f.write('HIDDEN_SIZE: %s \n' % str(HIDDEN_SIZE))
f.write('INPUT_SIZE: %s \n' % str(INPUT_SIZE))
f.write('TIME_STEP: %s \n' % str(TIME_STEP))
f.write('Running time: %s Seconds' % str(E_time - S_time))
f.close()
