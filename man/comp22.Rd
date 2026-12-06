\name{comp22}
\alias{comp22}
\title{Removing NA from dataset}
\usage{
comp22
}
\description{
Converting character into numbers
}
\examples{

## Origin: df<-df[complete.cases(df), ]
           df<-df[complete.cases(df$conv), ]
## Usage: df<-comp22(df)  
          df<-comp22(df, conv)
}