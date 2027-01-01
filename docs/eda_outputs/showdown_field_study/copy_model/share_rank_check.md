# Within-contest ranking check of the share model (noisy ownership + salary, out-of-fold)

204 contests with salary data. median Spearman(predicted share, actual share) = 0.606.

Average ACTUAL share kept by the quartile of lineups the model calls most crowded vs least crowded, inside each contest:
```
        contests  median_rho  actual_share_most_crowded_quartile  actual_share_least_crowded_quartile
bucket                                                                                               
<1.5K         54       0.512                               0.324                                0.950
1.5-5K        36       0.541                               0.248                                0.933
5-25K         30       0.615                               0.139                                0.897
>25K          84       0.729                               0.055                                0.842
```