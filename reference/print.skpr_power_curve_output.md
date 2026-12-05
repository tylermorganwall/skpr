# Print evaluation information

Prints design evaluation information below the data.frame of power
values

Note: If options("skpr.ANSI") is `NULL` or `TRUE`, ANSI codes will be
used during printing to prettify the output. If this is `FALSE`, only
ASCII will be used.

## Usage

``` r
# S3 method for class 'skpr_power_curve_output'
print(x, ...)
```

## Arguments

- x:

  The x of the evaluation functions in skpr

- ...:

  Additional arguments.

## Examples

``` r
#Generate/evaluate a design and print its information
factorialcoffee = expand.grid(cost = c(1, 2),
                              type = as.factor(c("Kona",
                                                 "Colombian",
                                                 "Ethiopian",
                                                 "Sumatra")),
                              size = as.factor(c("Short",
                                                 "Grande",
                                                 "Venti")))

coffee_curves = calculate_power_curves(candidateset = factorialcoffee,
                                      model = ~(cost + size + type)^2,
                                      trials = 30:40, plot_results = FALSE)
coffee_curves
#>       parameter            type     power trials effectsize random_seed
#> 1   (Intercept)    effect.power 0.6824668     30          1         123
#> 2          cost    effect.power 0.6799517     30          1         123
#> 3          size    effect.power 0.3791078     30          1         123
#> 4          type    effect.power 0.4560133     30          1         123
#> 5     cost:size    effect.power 0.3790878     30          1         123
#> 6     cost:type    effect.power 0.4423899     30          1         123
#> 7     size:type    effect.power 0.6236012     30          1         123
#> 8   (Intercept) parameter.power 0.6824668     30          1         123
#> 9          cost parameter.power 0.6799517     30          1         123
#> 10        size1 parameter.power 0.4026312     30          1         123
#> 11        size2 parameter.power 0.4053929     30          1         123
#> 12        type1 parameter.power 0.2837707     30          1         123
#> 13        type2 parameter.power 0.2812668     30          1         123
#> 14        type3 parameter.power 0.3061596     30          1         123
#> 15   cost:size1 parameter.power 0.4042969     30          1         123
#> 16   cost:size2 parameter.power 0.4020228     30          1         123
#> 17   cost:type1 parameter.power 0.2809834     30          1         123
#> 18   cost:type2 parameter.power 0.2809834     30          1         123
#> 19   cost:type3 parameter.power 0.2961708     30          1         123
#> 20  size1:type1 parameter.power 0.1600475     30          1         123
#> 21  size2:type1 parameter.power 0.1608799     30          1         123
#> 22  size1:type2 parameter.power 0.1605808     30          1         123
#> 23  size2:type2 parameter.power 0.1727783     30          1         123
#> 24  size1:type3 parameter.power 0.1776761     30          1         123
#> 25  size2:type3 parameter.power 0.1658289     30          1         123
#> 26  (Intercept)    effect.power 0.7008080     31          1         123
#> 27         cost    effect.power 0.6957588     31          1         123
#> 28         size    effect.power 0.3857648     31          1         123
#> 29         type    effect.power 0.4713638     31          1         123
#> 30    cost:size    effect.power 0.3857370     31          1         123
#> 31    cost:type    effect.power 0.4666135     31          1         123
#> 32    size:type    effect.power 0.6014290     31          1         123
#> 33  (Intercept) parameter.power 0.7008080     31          1         123
#> 34         cost parameter.power 0.6957588     31          1         123
#> 35        size1 parameter.power 0.4158525     31          1         123
#> 36        size2 parameter.power 0.4106609     31          1         123
#> 37        type1 parameter.power 0.2857955     31          1         123
#> 38        type2 parameter.power 0.3074692     31          1         123
#> 39        type3 parameter.power 0.3032440     31          1         123
#> 40   cost:size1 parameter.power 0.4115382     31          1         123
#> 41   cost:size2 parameter.power 0.4115382     31          1         123
#> 42   cost:type1 parameter.power 0.2864825     31          1         123
#> 43   cost:type2 parameter.power 0.3017406     31          1         123
#> 44   cost:type3 parameter.power 0.3006589     31          1         123
#> 45  size1:type1 parameter.power 0.1628038     31          1         123
#> 46  size2:type1 parameter.power 0.1622549     31          1         123
#> 47  size1:type2 parameter.power 0.1672023     31          1         123
#> 48  size2:type2 parameter.power 0.1806924     31          1         123
#> 49  size1:type3 parameter.power 0.1853235     31          1         123
#> 50  size2:type3 parameter.power 0.1842799     31          1         123
#> 51  (Intercept)    effect.power 0.7201890     32          1         123
#> 52         cost    effect.power 0.7114742     32          1         123
#> 53         size    effect.power 0.4097350     32          1         123
#> 54         type    effect.power 0.4957242     32          1         123
#> 55    cost:size    effect.power 0.4026865     32          1         123
#> 56    cost:type    effect.power 0.4843502     32          1         123
#> 57    size:type    effect.power 0.6119719     32          1         123
#> 58  (Intercept) parameter.power 0.7201890     32          1         123
#> 59         cost parameter.power 0.7114742     32          1         123
#> 60        size1 parameter.power 0.4273403     32          1         123
#> 61        size2 parameter.power 0.4404718     32          1         123
#> 62        type1 parameter.power 0.3065325     32          1         123
#> 63        type2 parameter.power 0.3136380     32          1         123
#> 64        type3 parameter.power 0.3151921     32          1         123
#> 65   cost:size1 parameter.power 0.4184315     32          1         123
#> 66   cost:size2 parameter.power 0.4313056     32          1         123
#> 67   cost:type1 parameter.power 0.3059611     32          1         123
#> 68   cost:type2 parameter.power 0.3059611     32          1         123
#> 69   cost:type3 parameter.power 0.3069861     32          1         123
#> 70  size1:type1 parameter.power 0.1834233     32          1         123
#> 71  size2:type1 parameter.power 0.1698106     32          1         123
#> 72  size1:type2 parameter.power 0.1818894     32          1         123
#> 73  size2:type2 parameter.power 0.1837990     32          1         123
#> 74  size1:type3 parameter.power 0.1695621     32          1         123
#> 75  size2:type3 parameter.power 0.1841228     32          1         123
#> 76  (Intercept)    effect.power 0.7281813     33          1         123
#> 77         cost    effect.power 0.7252330     33          1         123
#> 78         size    effect.power 0.4418993     33          1         123
#> 79         type    effect.power 0.5085170     33          1         123
#> 80    cost:size    effect.power 0.4213750     33          1         123
#> 81    cost:type    effect.power 0.5011963     33          1         123
#> 82    size:type    effect.power 0.6918551     33          1         123
#> 83  (Intercept) parameter.power 0.7281813     33          1         123
#> 84         cost parameter.power 0.7252330     33          1         123
#> 85        size1 parameter.power 0.4616058     33          1         123
#> 86        size2 parameter.power 0.4547752     33          1         123
#> 87        type1 parameter.power 0.3103100     33          1         123
#> 88        type2 parameter.power 0.3128871     33          1         123
#> 89        type3 parameter.power 0.3181886     33          1         123
#> 90   cost:size1 parameter.power 0.4392456     33          1         123
#> 91   cost:size2 parameter.power 0.4392456     33          1         123
#> 92   cost:type1 parameter.power 0.3106586     33          1         123
#> 93   cost:type2 parameter.power 0.3106586     33          1         123
#> 94   cost:type3 parameter.power 0.3106586     33          1         123
#> 95  size1:type1 parameter.power 0.1901636     33          1         123
#> 96  size2:type1 parameter.power 0.1722027     33          1         123
#> 97  size1:type2 parameter.power 0.1912012     33          1         123
#> 98  size2:type2 parameter.power 0.1900350     33          1         123
#> 99  size1:type3 parameter.power 0.1741560     33          1         123
#> 100 size2:type3 parameter.power 0.1871947     33          1         123
#> 101 (Intercept)    effect.power 0.7467532     34          1         123
#> 102        cost    effect.power 0.7376450     34          1         123
#> 103        size    effect.power 0.4411719     34          1         123
#> 104        type    effect.power 0.5438116     34          1         123
#> 105   cost:size    effect.power 0.4260546     34          1         123
#> 106   cost:type    effect.power 0.5185534     34          1         123
#> 107   size:type    effect.power 0.7121325     34          1         123
#> 108 (Intercept) parameter.power 0.7467532     34          1         123
#> 109        cost parameter.power 0.7376450     34          1         123
#> 110       size1 parameter.power 0.4583719     34          1         123
#> 111       size2 parameter.power 0.4585372     34          1         123
#> 112       type1 parameter.power 0.3166744     34          1         123
#> 113       type2 parameter.power 0.3193503     34          1         123
#> 114       type3 parameter.power 0.3510963     34          1         123
#> 115  cost:size1 parameter.power 0.4464771     34          1         123
#> 116  cost:size2 parameter.power 0.4464771     34          1         123
#> 117  cost:type1 parameter.power 0.3149170     34          1         123
#> 118  cost:type2 parameter.power 0.3149170     34          1         123
#> 119  cost:type3 parameter.power 0.3315543     34          1         123
#> 120 size1:type1 parameter.power 0.1906111     34          1         123
#> 121 size2:type1 parameter.power 0.1736115     34          1         123
#> 122 size1:type2 parameter.power 0.1730124     34          1         123
#> 123 size2:type2 parameter.power 0.1934250     34          1         123
#> 124 size1:type3 parameter.power 0.1915175     34          1         123
#> 125 size2:type3 parameter.power 0.1998464     34          1         123
#> 126 (Intercept)    effect.power 0.7744595     35          1         123
#> 127        cost    effect.power 0.7500965     35          1         123
#> 128        size    effect.power 0.4555218     35          1         123
#> 129        type    effect.power 0.5718310     35          1         123
#> 130   cost:size    effect.power 0.4438808     35          1         123
#> 131   cost:type    effect.power 0.5352030     35          1         123
#> 132   size:type    effect.power 0.7187701     35          1         123
#> 133 (Intercept) parameter.power 0.7744595     35          1         123
#> 134        cost parameter.power 0.7500965     35          1         123
#> 135       size1 parameter.power 0.4584349     35          1         123
#> 136       size2 parameter.power 0.4891384     35          1         123
#> 137       type1 parameter.power 0.3204516     35          1         123
#> 138       type2 parameter.power 0.3550327     35          1         123
#> 139       type3 parameter.power 0.3589991     35          1         123
#> 140  cost:size1 parameter.power 0.4536851     35          1         123
#> 141  cost:size2 parameter.power 0.4664493     35          1         123
#> 142  cost:type1 parameter.power 0.3190901     35          1         123
#> 143  cost:type2 parameter.power 0.3356799     35          1         123
#> 144  cost:type3 parameter.power 0.3356799     35          1         123
#> 145 size1:type1 parameter.power 0.1747532     35          1         123
#> 146 size2:type1 parameter.power 0.1948480     35          1         123
#> 147 size1:type2 parameter.power 0.1997662     35          1         123
#> 148 size2:type2 parameter.power 0.2025644     35          1         123
#> 149 size1:type3 parameter.power 0.1941254     35          1         123
#> 150 size2:type3 parameter.power 0.2007035     35          1         123
#> 151 (Intercept)    effect.power 0.7833129     36          1         123
#> 152        cost    effect.power 0.7627026     36          1         123
#> 153        size    effect.power 0.4925551     36          1         123
#> 154        type    effect.power 0.5751561     36          1         123
#> 155   cost:size    effect.power 0.4613127     36          1         123
#> 156   cost:type    effect.power 0.5512069     36          1         123
#> 157   size:type    effect.power 0.7484414     36          1         123
#> 158 (Intercept) parameter.power 0.7833129     36          1         123
#> 159        cost parameter.power 0.7627026     36          1         123
#> 160       size1 parameter.power 0.4977308     36          1         123
#> 161       size2 parameter.power 0.4977308     36          1         123
#> 162       type1 parameter.power 0.3444538     36          1         123
#> 163       type2 parameter.power 0.3594919     36          1         123
#> 164       type3 parameter.power 0.3594919     36          1         123
#> 165  cost:size1 parameter.power 0.4733657     36          1         123
#> 166  cost:size2 parameter.power 0.4733657     36          1         123
#> 167  cost:type1 parameter.power 0.3397409     36          1         123
#> 168  cost:type2 parameter.power 0.3397409     36          1         123
#> 169  cost:type3 parameter.power 0.3397409     36          1         123
#> 170 size1:type1 parameter.power 0.2054387     36          1         123
#> 171 size2:type1 parameter.power 0.2054387     36          1         123
#> 172 size1:type2 parameter.power 0.1974306     36          1         123
#> 173 size2:type2 parameter.power 0.2054387     36          1         123
#> 174 size1:type3 parameter.power 0.2054387     36          1         123
#> 175 size2:type3 parameter.power 0.1974306     36          1         123
#> 176 (Intercept)    effect.power 0.8094556     37          1         123
#> 177        cost    effect.power 0.7790389     37          1         123
#> 178        size    effect.power 0.5005473     37          1         123
#> 179        type    effect.power 0.6069612     37          1         123
#> 180   cost:size    effect.power 0.4648473     37          1         123
#> 181   cost:type    effect.power 0.5733489     37          1         123
#> 182   size:type    effect.power 0.7689709     37          1         123
#> 183 (Intercept) parameter.power 0.8094556     37          1         123
#> 184        cost parameter.power 0.7790389     37          1         123
#> 185       size1 parameter.power 0.5095474     37          1         123
#> 186       size2 parameter.power 0.5076255     37          1         123
#> 187       type1 parameter.power 0.3657625     37          1         123
#> 188       type2 parameter.power 0.3619226     37          1         123
#> 189       type3 parameter.power 0.3633412     37          1         123
#> 190  cost:size1 parameter.power 0.4819740     37          1         123
#> 191  cost:size2 parameter.power 0.4819740     37          1         123
#> 192  cost:type1 parameter.power 0.3445838     37          1         123
#> 193  cost:type2 parameter.power 0.3445838     37          1         123
#> 194  cost:type3 parameter.power 0.3445838     37          1         123
#> 195 size1:type1 parameter.power 0.2080757     37          1         123
#> 196 size2:type1 parameter.power 0.1993894     37          1         123
#> 197 size1:type2 parameter.power 0.2016061     37          1         123
#> 198 size2:type2 parameter.power 0.2024004     37          1         123
#> 199 size1:type3 parameter.power 0.2067864     37          1         123
#> 200 size2:type3 parameter.power 0.2054389     37          1         123
#> 201 (Intercept)    effect.power 0.8070466     38          1         123
#> 202        cost    effect.power 0.7962184     38          1         123
#> 203        size    effect.power 0.5168919     38          1         123
#> 204        type    effect.power 0.6138275     38          1         123
#> 205   cost:size    effect.power 0.4893051     38          1         123
#> 206   cost:type    effect.power 0.5947261     38          1         123
#> 207   size:type    effect.power 0.7668130     38          1         123
#> 208 (Intercept) parameter.power 0.8070466     38          1         123
#> 209        cost parameter.power 0.7962184     38          1         123
#> 210       size1 parameter.power 0.5116753     38          1         123
#> 211       size2 parameter.power 0.5383000     38          1         123
#> 212       type1 parameter.power 0.3521293     38          1         123
#> 213       type2 parameter.power 0.3702068     38          1         123
#> 214       type3 parameter.power 0.3914188     38          1         123
#> 215  cost:size1 parameter.power 0.4910267     38          1         123
#> 216  cost:size2 parameter.power 0.5103905     38          1         123
#> 217  cost:type1 parameter.power 0.3495862     38          1         123
#> 218  cost:type2 parameter.power 0.3495862     38          1         123
#> 219  cost:type3 parameter.power 0.3773299     38          1         123
#> 220 size1:type1 parameter.power 0.2098535     38          1         123
#> 221 size2:type1 parameter.power 0.2088104     38          1         123
#> 222 size1:type2 parameter.power 0.2019503     38          1         123
#> 223 size2:type2 parameter.power 0.2114320     38          1         123
#> 224 size1:type3 parameter.power 0.2106511     38          1         123
#> 225 size2:type3 parameter.power 0.2375029     38          1         123
#> 226 (Intercept)    effect.power 0.8212234     39          1         123
#> 227        cost    effect.power 0.8143658     39          1         123
#> 228        size    effect.power 0.5340423     39          1         123
#> 229        type    effect.power 0.6235474     39          1         123
#> 230   cost:size    effect.power 0.5131909     39          1         123
#> 231   cost:type    effect.power 0.6153382     39          1         123
#> 232   size:type    effect.power 0.8319694     39          1         123
#> 233 (Intercept) parameter.power 0.8212234     39          1         123
#> 234        cost parameter.power 0.8143658     39          1         123
#> 235       size1 parameter.power 0.5311678     39          1         123
#> 236       size2 parameter.power 0.5393175     39          1         123
#> 237       type1 parameter.power 0.3762374     39          1         123
#> 238       type2 parameter.power 0.3951231     39          1         123
#> 239       type3 parameter.power 0.3844222     39          1         123
#> 240  cost:size1 parameter.power 0.5191018     39          1         123
#> 241  cost:size2 parameter.power 0.5191018     39          1         123
#> 242  cost:type1 parameter.power 0.3548121     39          1         123
#> 243  cost:type2 parameter.power 0.3822490     39          1         123
#> 244  cost:type3 parameter.power 0.3822490     39          1         123
#> 245 size1:type1 parameter.power 0.2082077     39          1         123
#> 246 size2:type1 parameter.power 0.2100704     39          1         123
#> 247 size1:type2 parameter.power 0.2154904     39          1         123
#> 248 size2:type2 parameter.power 0.2122463     39          1         123
#> 249 size1:type3 parameter.power 0.2346810     39          1         123
#> 250 size2:type3 parameter.power 0.2167315     39          1         123
#> 251 (Intercept)    effect.power 0.8303513     40          1         123
#> 252        cost    effect.power 0.8303912     40          1         123
#> 253        size    effect.power 0.5370037     40          1         123
#> 254        type    effect.power 0.6476815     40          1         123
#> 255   cost:size    effect.power 0.5160100     40          1         123
#> 256   cost:type    effect.power 0.6390699     40          1         123
#> 257   size:type    effect.power 0.7813222     40          1         123
#> 258 (Intercept) parameter.power 0.8303513     40          1         123
#> 259        cost parameter.power 0.8303912     40          1         123
#> 260       size1 parameter.power 0.5483432     40          1         123
#> 261       size2 parameter.power 0.5432033     40          1         123
#> 262       type1 parameter.power 0.3922464     40          1         123
#> 263       type2 parameter.power 0.3872300     40          1         123
#> 264       type3 parameter.power 0.3925623     40          1         123
#> 265  cost:size1 parameter.power 0.5269844     40          1         123
#> 266  cost:size2 parameter.power 0.5269844     40          1         123
#> 267  cost:type1 parameter.power 0.3900963     40          1         123
#> 268  cost:type2 parameter.power 0.3866960     40          1         123
#> 269  cost:type3 parameter.power 0.3866960     40          1         123
#> 270 size1:type1 parameter.power 0.2184529     40          1         123
#> 271 size2:type1 parameter.power 0.2153306     40          1         123
#> 272 size1:type2 parameter.power 0.2177991     40          1         123
#> 273 size2:type2 parameter.power 0.2368439     40          1         123
#> 274 size1:type3 parameter.power 0.2358038     40          1         123
#> 275 size2:type3 parameter.power 0.2208479     40          1         123
#> No errors or warnings encountered during power curve generation!
```
