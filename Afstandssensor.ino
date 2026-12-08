#include <ESP8266WiFi.h>
#include <ESP8266HTTPClient.h>
#include <time.h>
#include <sys/time.h>

const char* ssid = "telefon";
const char* password = "marcusja";

const int trigPin = D5;
const int echoPin = D6;


void syncClock() {

  configTime(0, 0,
             "pool.ntp.org",
             "time.google.com");

  Serial.println("Synchronizing clock...");

  while (time(nullptr) < 1700000000) {
    delay(500);
    Serial.print(".");
  }

  Serial.println("\nClock synchronized");
}


void sendDistance(float distance, String timestamp) {

  if (WiFi.status() != WL_CONNECTED) {
    Serial.println("WiFi disconnected");
    return;
  }

  WiFiClient client;
  HTTPClient http;

  //String url = "http://51.20.88.33:8001/measurement";
  String url = "http://51.20.88.33:8001/measurement";
  url += "?distance_cm=";
  url += String(distance, 2);
  url += "&sensor_id=";
  url += ESP.getChipId();
  url += "&measured_at=";
  url += timestamp;


  Serial.println(url);

  http.begin(client, url);

  int response = http.GET();

  Serial.print("HTTP response: ");
  Serial.println(response);

  if (response > 0) {
    Serial.println(http.getString());
  } else {
    Serial.println(http.errorToString(response));
  }

  http.end();
}


float measureDistance() {
  digitalWrite(trigPin, LOW);
  delayMicroseconds(2);

  digitalWrite(trigPin, HIGH);
  delayMicroseconds(10);
  digitalWrite(trigPin, LOW);

  unsigned long duration = pulseIn(echoPin, HIGH, 30000);

  if (duration == 0) {
    return -1;
  }

  return duration * 0.0343 / 2.0;
}

void testConnection() {
  WiFiClient client;

  Serial.println("Testing connection...");

  if (client.connect("192.168.1.214", 8001)) {
    Serial.println("TCP connection successful!");
    client.stop();
  } else {
    Serial.println("TCP connection FAILED!");
  }
}

String getTimestamp() {

  struct timeval tv;
  gettimeofday(&tv, nullptr);

  char buffer[24];

  uint64_t timestamp=(uint64_t)tv.tv_sec * 1000 + tv.tv_usec / 1000;

  snprintf(buffer, sizeof(buffer), "%llu",
           (unsigned long long)timestamp);

  return String(buffer);

}


void setup() {
  Serial.begin(115200);
  WiFi.begin(ssid, password);

  while (WiFi.status() != WL_CONNECTED) {
    delay(500);
    Serial.print(".");
  }

  Serial.println("\nConnected!");
  Serial.println(WiFi.localIP());

  syncClock();

  pinMode(trigPin, OUTPUT);
  pinMode(echoPin, INPUT);
}

void loop() {

/*/
  testConnection();
  delay(1000);
  */

  float distance = measureDistance();

  Serial.println(distance);
  String timestamp = getTimestamp();
  sendDistance(distance, timestamp);
  delay(500);
  

}
