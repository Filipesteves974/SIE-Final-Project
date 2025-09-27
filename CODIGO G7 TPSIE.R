library(ggplot2)
library(ISLR)
library(ROCR)
library(nnet)
library(vip)
library(tidymodels)
data(Default)

#1.
#Tipos de Variávies 
str(Default)
#Estatísticas Básicas
summary(Default)
#Para as variáveis numéricas as únicas estatísticas básicas que não estão incluídas são 
#o desvio padrão e a variância
desvio_padrao_balance<-sd(Default$balance);desvio_padrao_balance
variancia_balance<-desvio_padrao_balance^2;variancia_balance

desvio_padrao_income<-sd(Default$income);desvio_padrao_income
variancia_income<-desvio_padrao_income^2;variancia_income

hist(Default$balance, col="blue",main="Distribuição da Variável Balance")
hist(Default$income, col="lightblue",main="Distribuição da Variável Income")


#2.
ggplot(Default,aes(x=balance,y=income,color=default)) + geom_point(alpha=0.7)+
  labs(title="Scatter-Plot: Balance vs Income", x="Balance", y="Income", color="Default")+
  scale_color_manual(values=c("No"="blue", "Yes"="green"))+theme_minimal()


#3.
# Boxplot de balance por default
boxplot(balance ~ default, data = Default, main="Balance por Default", col=c("skyblue", "lightgreen"))

# Boxplot de income por default
boxplot(income ~ default, data = Default, main="Income por Default", col=c("green", "blue"))

#4
# Boxplot de balance por student
boxplot(balance ~ student, data = Default, main="Balance por Estudante", col=c("blue", "lightblue"))

#5
#a
model_lm_5<-glm(default~balance+income, data=Default, family=binomial)

summary(model_lm_5)

#b
#Prever Probabilidades
probabilidades<-predict(model_lm_5, type="response");probabilidades
threshold<-0.5
class<-ifelse(probabilidades>=threshold,"Yes","No")

#Matriz de confusão
table(Prediction=class,Real=Default$default)

#Curva ROC e AUC
model_pred<-prediction(probabilidades,Default$default);model_pred
model_prf <- performance(model_pred, measure = "tpr", x.measure = "fpr")
#Plot da Curva ROC
plot(model_prf,col="darkblue",main="ROC Curve")

#Calcular AUC
auc<-performance(model_pred,"auc")@y.values[[1]];auc
cat("AUC:", round(auc, 5))

#c
#Probabilidade de um cliente novo ter o valor de Default (Yes), no variável default
novo_cliente<-data.frame(income=35000,balance=2000)
predict(model_lm_5, newdata=novo_cliente, type="response")

#d
#Probabilidade de um cliente novo não pagar o cartão de crédito 
#ou seja a probabilidade de um cliente novo ter o valor de Default (Yes), no variável default
novo_cliente_2<-data.frame(income=50000,balance=1500)
predict(model_lm_5, newdata=novo_cliente_2, type="response")

#e
odds<-0.37
#odds=p/(1-p)
#p=odds/(1+odds)

p<-odds/(1+odds)
cat("The fraction of people with an odds of 0.37 of defaulting on their credit card
payment will in fact default is:", round(p,5))


#6
#a
model_lm_6<-glm(default~student + balance + income, data=Default, family=binomial)

summary(model_lm_6)

#Prever Probabilidades
probabilidades2<-predict(model_lm_6, type="response");probabilidades2
threshold2<-0.5
class2<-ifelse(probabilidades2>=threshold2,"Yes","No")

#Matriz de confusão
table(Prediction=class2,Real=Default$default)

#Curva ROC e AUC
model_pred2<-prediction(probabilidades2,Default$default);model_pred2
model_prf2 <- performance(model_pred2, measure = "tpr", x.measure = "fpr")
#Plot da Curva ROC
plot(model_prf2,col="darkgreen",main="ROC Curve")

#Calcular AUC
auc2<-performance(model_pred2,"auc")@y.values[[1]];auc2
cat("AUC:", round(auc2, 5))

#b
vip(model_lm_6, num_features=3,geom="col",aesthetics = list(fill="darkgreen"))+ggtitle("Importância das variáveis no modelo com student")

#c
novo_cliente_3_estudante<-data.frame(income=35000, balance=2000, student="Yes")
novo_cliente_3_n_estudante<-data.frame(income=35000, balance=2000, student="No")

novo_cliente_4_estudante<-data.frame(income=50000, balance=1500, student="Yes")
novo_cliente_4_n_estudante<-data.frame(income=50000, balance=1500, student="No")

pred_3<-predict(model_lm_6,newdata = novo_cliente_3_estudante, type="response");pred_3
pred_3_n<-predict(model_lm_6,newdata = novo_cliente_3_n_estudante, type="response");pred_3_n

pred_4<-predict(model_lm_6,newdata = novo_cliente_4_estudante, type="response");pred_4
pred_4_n<-predict(model_lm_6,newdata = novo_cliente_4_n_estudante, type="response");pred_4_n

#d

balance_vals <- seq(min(Default$balance), max(Default$balance), length.out = 200)
income_medio <- mean(Default$income)


dados_6d <- expand.grid(balance = balance_vals, student = c("Yes", "No"))
dados_6d$income <- income_medio
dados_6d$prob <- predict(model_lm_6, newdata = dados_6d, type = "response")


taxas_reais <- aggregate(default == "Yes" ~ student, data = Default, mean)
colnames(taxas_reais)[2] <- "taxa_default"

ggplot(dados_6d, aes(x = balance, y = prob, color = student)) +
  geom_line(linewidth = 1) +
  geom_hline(data = taxas_reais, aes(yintercept = taxa_default, color = student),
             linetype = "dashed") +
  labs(title = "Taxa prevista de default vs Balance por grupo Student",
       x = "Balance", y = "Probabilidade Prevista de Default",
       color = "Student") +
  theme_minimal()



#7.
#a
#Garantir Aleatoridade
set.seed(123)

split<-initial_split(Default,prop = 0.70, strata = default)
train<-training(split)
validation<-testing(split)

#b
model_lm_7<-glm(default~income+balance,data=train, family=binomial)

#c
probabilidades7c<-predict(model_lm_7,newdata=validation, type="response");probabilidades7c
threshold7c<-0.5
class7c<-ifelse(probabilidades7c>=threshold7c,"Yes","No");class7c

#d
acerto_do_teste<-mean(class7c == validation$default);acerto_do_teste
erro_do_teste<-1-acerto_do_teste;erro_do_teste
cat("O modelo errou", round(erro_do_teste*100,5) ,"% das classificações no conjunto de validação")

#e
model_lm_7e <- glm(default~income+balance+student, data=train, family=binomial)
prob_7e <- predict(model_lm_7e, newdata=validation, type="response")
class_7e <- ifelse(prob_7e >= 0.5, "Yes", "No")
erro_7e <- mean(class_7e != validation$default)
cat("Erro com student:", round(erro_7e, 5))
# Erro do modelo SEM student (já calculado em 7d)
erro_sem_student <- erro_do_teste

# Erro do modelo COM student (calculado em 7e)
erro_com_student <- erro_7e

cat("Erro sem student:", round(erro_sem_student, 5))
cat("Erro com student:", round(erro_com_student, 5))

# Comparação
if (erro_com_student < erro_sem_student) {
  cat("Incluir a variável 'student' reduziu o erro de teste.\n")
} else if (erro_com_student > erro_sem_student) {
  cat("Incluir a variável 'student' aumentou o erro de teste.\n")
} else {
  cat("Incluir a variável 'student' não alterou o erro de teste.\n")
}

#8
#Após a análise dos dois modelos propostos — com e sem a variável student —, observou-se que o modelo 2, embora inclua uma variável adicional estatisticamente significativa,
#não apresentou melhor desempenho preditivo no conjunto de validação.
#O seu erro de teste (2.73%) foi ligeiramente superior ao do modelo 1 (2.67%). Esta diferença é pequena,
#mas indica que a inclusão de student não melhora a capacidade preditiva geral do modelo.
#Ainda assim, o modelo 2 oferece vantagens práticas importantes, nomeadamente a possibilidade de diferenciar 
#limites de crédito para estudantes e não-estudantes, como evidenciado na Questão 9. Essa distinção pode ser relevante para a estratégia do banco,
#mesmo que o ganho em precisão estatística seja marginal.
#Assim, se o objetivo do banco for ter um modelo mais simples e focado no desempenho estatístico puro, o modelo 1 é preferível.
#No entanto, se houver interesse em separar os clientes em grupos mais específicos e personalizar políticas de risco, recomenda-se o modelo 2 pela sua maior flexibilidade operacional.


#9
faixa_income <- c(5000, 10000, 20000, 30000, 40000, 50000, 75000)
max_balances <- function(income_valores, student_status) {
  sapply(income_valores, function(i) {
    find_cut <- function(balance) {
      prob <- predict(model_lm_6, data.frame(income = i, balance = balance, student = student_status), type = "response")
      return(prob - 0.15)
    }
    uniroot(find_cut, c(0, 3000))$root
  })
}
limite_non <- max_balances(faixa_income, "No")
limite_yes <- max_balances(faixa_income, "Yes")
tabela_limites <- data.frame(
  Income = paste0("(", c(750, faixa_income[-length(faixa_income)]), " – ", faixa_income, "]"),
  `Non-Students` = round(limite_non, 2),
  Students = round(limite_yes, 2)
)
print(tabela_limites)

