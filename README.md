Machine Learning Classification of Real-World Firewall Traffic Logs: A Pre-Decision versus Retrospective Feature Comparison
Team Members: Subin Shrestha (B01058566) • Sheshraman Chaudhary (B01080745) • Sagar Shrestha (B01077683) • Mohammed Asfaq (B01081260) • Dipen Thapa (B01076253)
COM747 Data Science and Machine Learning, Ulster University

Abstract—
Can ports alone predict how a firewall recorded a connection?
We compared four supervised classifiers and a majority baseline on university firewall logs.
After removing 8,362 exact repeats, 57,170 distinct records remained.
A stratified validation set determined model choice using macro-F1.
On 11,43 held-out records, port-only three-nearest-neighbour classification achieved 0.7078 macro-F1.
A random forest using additional retrospective measurements achieved 0.8253, yet correctly identified only two of eleven reset-both cases
Within-algorithm validation gains ranged from 0.0085 to 0.1393. For unseen port pairs, port-only accuracy fell to 94.85%.
A supplementary five-fold check on training rows found that port-only three-neighbour classification missed all 32 resets.
The logs support retrospective comparison with past policy.
Their accuracy provides little evidence about how rare actions are handled when a connection begins.
