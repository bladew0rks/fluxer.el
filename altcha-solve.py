#!/usr/bin/env python3

# i wrote this in python since lisp would fucking shit itself perf wise
import base64
import hashlib
import json
import sys
import time

GIVE_UP_AFTER_SECONDS = 120
HIGHEST_COUNTER = 0xFFFFFFFF


def hash_name(algorithm):
    return algorithm.replace("-", "").lower()


def pbkdf2_key(algorithm, password, salt, cost, length):
    digest = hash_name(algorithm.split("/", 1)[1])
    return hashlib.pbkdf2_hmac(digest, password, salt, cost, dklen=length)


def repeated_hash_key(algorithm, password, salt, cost, length):
    hash_function = getattr(hashlib, hash_name(algorithm))
    data = salt + password
    for _ in range(max(1, cost)):
        data = hash_function(data).digest()
    return data[:length]


def make_key(algorithm, password, salt, cost, length):
    if algorithm.startswith("PBKDF2/"):
        return pbkdf2_key(algorithm, password, salt, cost, length)
    if algorithm in ("SHA-256", "SHA-384", "SHA-512"):
        return repeated_hash_key(algorithm, password, salt, cost, length)
    sys.exit(f"unsupported captcha algorithm: {algorithm}")


def answer(challenge, counter, key, milliseconds):
    payload = {
        "challenge": {
            "parameters": challenge["parameters"],
            "signature": challenge["signature"],
        },
        "solution": {
            "counter": counter,
            "derivedKey": key.hex(),
            "time": milliseconds,
        },
    }
    text = json.dumps(payload, separators=(",", ":"))
    return base64.b64encode(text.encode()).decode()


def solve(challenge):
    settings = challenge["parameters"]
    algorithm = settings["algorithm"]
    cost = int(settings["cost"])
    length = int(settings["keyLength"])
    nonce = bytes.fromhex(settings["nonce"])
    salt = bytes.fromhex(settings["salt"])
    wanted_start = settings["keyPrefix"].lower()
    started = time.monotonic()

    for counter in range(HIGHEST_COUNTER + 1):
        password = nonce + counter.to_bytes(4, "big")
        key = make_key(algorithm, password, salt, cost, length)
        seconds = time.monotonic() - started
        if key.hex().startswith(wanted_start):
            return answer(challenge, counter, key, round(seconds * 1000, 1))
        if seconds > GIVE_UP_AFTER_SECONDS:
            sys.exit("captcha: gave up after two minutes")

    sys.exit("captcha: no solution")


if __name__ == "__main__":
    print(solve(json.load(sys.stdin)))
