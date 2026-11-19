#!/usr/bin/env bash

awk '{ system("flatpak install --system -y "$1) }' flatpaks.txt
